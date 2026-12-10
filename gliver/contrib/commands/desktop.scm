;;; gliver/contrib/commands/desktop.scm --- Desktop commands
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (gliver contrib commands desktop)
  #:use-module (gliver core)
  #:use-module (gliver contrib utils xdg-desktop)
  #:use-module (gliver contrib ui gleui notifications)
  #:declarative? #f
  #:export (
            desktop-portals-reassign!
))

(define-command (desktop-portals-reassign!)
  "Re-export host session env, restart desktop portals, and reclaim notifications."
  ;; this is helpful to run after the services are claimed by another session
  ;; either via nested session or another display in another tty
  (xdg-desktop-update-activation-environment!)
  (when *notification-daemon-enabled*
    (notification-daemon-restart!)))
