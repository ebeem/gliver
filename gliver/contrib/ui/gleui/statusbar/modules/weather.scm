;;; gliver/contrib/ui/gleui/statusbar/modules/weather.scm --- Weather statusbar module
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (gliver contrib ui gleui statusbar modules weather)
  #:use-module (ice-9 format)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (web uri)
  #:use-module (gliver core config)
  #:use-module (gliver core logs)
  #:use-module (gliver contrib ui gleui statusbar state)
  #:use-module (gliver contrib ui gleui statusbar worker)
  #:declarative? #f
  #:export (
            make-module-weather
))

;; maybe better to just get json at this point? there is the 'j1' format
(define %weather-error-patterns
  '("unknown"
    "not available"
    "sorry"
    "<html"
    "<!doctype"))

(define (%valid-weather-response? res)
  "Return #t when wttr.in RES is valid"
  (and (string? res)
       (not (string-null? res))
       (not (any (lambda (pat)
                   (string-contains-ci res pat))
                 %weather-error-patterns))))

(define (%build-weather-url city weather-format language emoji)
  (let ((language-parameter (if (> (string-length language) 0)
                                (string-append "&lang=" language)
                                ""))
        (emoji-parameter (if (> (string-length emoji) 0)
                             (string-append "&emoji=" emoji)
                             "")))
    (format #f "wttr.in/~a?format=~a~a~a" (uri-encode city) weather-format language-parameter emoji-parameter)))

(define* (make-module-weather #:key
                              (id 'weather)
                              (section 'center)
                              (interval 900)  ; 15 minutes
                              (city "")       ; "" for auto-detect or "Paris"
                              (language "")   ; "" for not providing the language query or "fr"
                              (emoji "nerd")  ; "" for not providing the emoji query or "nerd"
                              (weather-format "%c+%t")
                              (bg-color *statusbar-bg-color*)
                              (fg-color *theme-fg-main*)
                              (border-radius 6)
                              (padding-x 10)
                              (padding-y 4))
  "Create an asynchronous Weather module using wttr.in.
Fetches data in a background thread so the Wayland main loop never freezes."

  (define %weather-mutex (make-mutex))
  (define %weather-cache "")
  (define %fetching? #f)

  (define (%apply-module-text! module text)
    (let ((dirty? #f))
      (with-mutex %weather-mutex
        (unless (equal? text (statusbar-module-text module))
          (statusbar-module-text-set! module text)
          (set! dirty? #t)))
      (when dirty?
        (statusbar-mark-render-dirty!))))

  (define (%spawn-weather-fetch! module)
    (call-with-new-thread
     (lambda ()
       (let ((next-text #f))
         (catch #t
           (lambda ()
             (let* ((url (%build-weather-url city weather-format language emoji))
                    (cmd (format #f "curl -fsSL --max-time 4 ~s" url))
                    (res (statusbar-execute-shell-command cmd)))
               (with-mutex %weather-mutex
                 (cond
                  ((%valid-weather-response? res)
                   (set! %weather-cache res)
                   (set! next-text res))
                  ((string-null? %weather-cache)
                   (set! %weather-cache "󰖐 Weather N/A")
                   (set! next-text %weather-cache))))))
           (lambda _ #f))
         (with-mutex %weather-mutex
           (set! %fetching? #f))
         (when next-text
           (%apply-module-text! module next-text))))))

  (define* (%fetch-weather-async! module #:optional (sync-text? #f))
    ;; skip immediately if a weather fetch is already in progress.
    (let ((start-fetch?
           (with-mutex %weather-mutex
             (if %fetching?
                 #f
                 (begin
                   (when sync-text?
                     (let ((target (if (string-null? %weather-cache)
                                       "󰖐 Loading…"
                                       %weather-cache)))
                       (unless (equal? target (statusbar-module-text module))
                         (statusbar-module-text-set! module target))))
                   (set! %fetching? #t)
                   #t)))))
      (when start-fetch?
        (%spawn-weather-fetch! module))))

  (define (%update module output)
    (%fetch-weather-async! module #t))

  (define (%handle-click button x y module output custom-data)
    (when (= button 272)
      (log-info "Statusbar: refreshing weather...")
      (%fetch-weather-async! module)))

  (make-statusbar-module
   #:id id
   #:name "Weather"
   #:section section
   #:interval interval
   #:bg-color bg-color
   #:fg-color fg-color
   #:border-radius border-radius
   #:padding-x padding-x
   #:padding-y padding-y
   #:update-fn %update
   #:on-click %handle-click))

(statusbar-register-module! 'weather make-module-weather)
