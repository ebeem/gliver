;;; gliver/contrib/integrations/pass.scm --- Pass Integration for Gliver
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module provides a simple way to input password in any scene with pass
;;; It handles:
;;;  - Getting pass entries
;;;  - Opening the palette pass and copying password using ~pass -c~ 

(define-module (gliver contrib integrations pass)
  #:use-module (ice-9 ftw)
  #:use-module (gliver core)
  #:use-module (gliver contrib ui gleui)
  #:declarative? #f
  #:export (
            *pass-store-directory*
            *pass-pango-formatter*
            pass-show-and-copy
))

(define-var *pass-store-directory*
  (or (getenv "PASSWORD_STORE_DIR")
      (string-append (getenv "HOME") "/.password-store"))
  "Default password store path.")

(define-var *pass-pango-formatter*
  "<b>~a</b>   <span alpha='65%'>~a</span>"
  "Pango format receiving entry basename and relative path.")

(define (%scan-pass-entries dir)
  (let* ((root       (string-trim-right dir #\/))
         (prefix-len (1+ (string-length root)))
         ;; for down, up, and skip (do nothing)
         (noop       (lambda (path stat acc) acc)))
    (reverse
     (file-system-fold
      (lambda (path stat acc)
        ;; don't enter version control directories
        (not (string=? (basename path) ".git")))
      (lambda (path stat acc)
        ;; leafs end with the suffix .gpg
        ;; strip the root path and the .gpg suffix then append the entry
        (if (string-suffix? ".gpg" path)
            (cons (string-drop-right (substring path prefix-len) 4)
                  acc)
            acc))
      noop
      noop
      noop
      (lambda (path stat errno acc)
        (log-warn "gleui-pass: ~a: ~a" path (strerror errno))
        acc)
      '()
      root))))

(define (%format-pass-entry entry)
  (apply format #f *pass-pango-formatter*
         (map gleui-pango-escape (list (basename entry) entry))))

(define-command (pass-show-and-copy)
  "Copy a selected entry from password-store to clipboard."
  (let ((entries (%scan-pass-entries *pass-store-directory*)))
    (gleui-palette-show
     (map %format-pass-entry entries)
     #:keys entries
     #:on-select
     (lambda (entry)
       (when (string? entry)
         (log-debug "gleui-pass: copy ~a" entry)
         (system* "sh" "-c" "exec pass show -c \"$1\" >/dev/null 2>&1 &" "_" entry))))))
