;;; gliver/core/libinput.scm --- Libinput Management
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module simplifies river libinput-manager and exposes high-level
;;; scheme options to it. It's mainly used by core/input.scm which is contains
;;; the actual interface user will use to configure their input.
;;;
;;; It handles:
;;;   - Translating Scheme booleans and symbols to libinput protocol enum constants
;;;   - Validating and building custom acceleration configs (accel-points)
;;;   - Mapping libinput property hooks to symbolic state keys

(define-module (gliver core libinput)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2)
  #:use-module (system foreign)
  #:use-module (gliver core-base)
  #:use-module (gliver river libinput-manager)
  #:declarative? #f
  #:export (
            *libinput-accel-profiles*
            *libinput-click-methods*
            libinput-resolve-binary-state
            libinput-resolve-enum
            libinput-normalize-accel-curves
            libinput-apply-option!
            libinput-apply-accel-points!
            *libinput-property-hooks*
))

;;; enum translation tables
;;; this mapping will make it easier to for user to use symbols rather than
;;; the lengthy enum variable, which is the more schemy way
(define %send-events-modes
  `((enabled                    . ,*libinput-send-events-enabled*)
    (disabled                   . ,*libinput-send-events-disabled*)
    (disabled-on-external-mouse . ,*libinput-send-events-disabled-on-external-mouse*)))

(define %tap-button-maps
  `((lrm . ,*libinput-tap-button-map-lrm*)
    (lmr . ,*libinput-tap-button-map-lmr*)))

(define %drag-lock-states
  `((disabled        . ,*libinput-drag-lock-disabled*)
    (timeout         . ,*libinput-drag-lock-enabled-timeout*)
    (enabled-timeout . ,*libinput-drag-lock-enabled-timeout*)
    (sticky          . ,*libinput-drag-lock-enabled-sticky*)
    (enabled-sticky  . ,*libinput-drag-lock-enabled-sticky*)))

(define %three-finger-drag-states
  `((disabled    . ,*libinput-three-finger-drag-disabled*)
    (3fg         . ,*libinput-three-finger-drag-enabled-3fg*)
    (enabled-3fg . ,*libinput-three-finger-drag-enabled-3fg*)
    (4fg         . ,*libinput-three-finger-drag-enabled-4fg*)
    (enabled-4fg . ,*libinput-three-finger-drag-enabled-4fg*)))

(define *libinput-accel-profiles*
  `((none     . ,*libinput-accel-profile-none*)
    (flat     . ,*libinput-accel-profile-flat*)
    (adaptive . ,*libinput-accel-profile-adaptive*)
    (custom   . ,*libinput-accel-profile-custom*)))

(define %accel-types
  `((fallback . ,*libinput-accel-type-fallback*)
    (motion   . ,*libinput-accel-type-motion*)
    (scroll   . ,*libinput-accel-type-scroll*)))

(define *libinput-click-methods*
  `((none         . ,*libinput-click-method-none*)
    (button-areas . ,*libinput-click-method-button-areas*)
    (clickfinger  . ,*libinput-click-method-clickfinger*)))

(define %clickfinger-button-maps
  `((lrm . ,*libinput-clickfinger-button-map-lrm*)
    (lmr . ,*libinput-clickfinger-button-map-lmr*)))

(define %scroll-methods
  `((no-scroll      . ,*libinput-scroll-method-no-scroll*)
    (none           . ,*libinput-scroll-method-no-scroll*)
    (two-finger     . ,*libinput-scroll-method-two-finger*)
    (edge           . ,*libinput-scroll-method-edge*)
    (on-button-down . ,*libinput-scroll-method-on-button-down*)))

(define (libinput-resolve-binary-state value disabled-const enabled-const)
  "Resolve VALUE to DISABLED-CONST or ENABLED-CONST.
The purpose of this helper function is to simplify the many functions in libinput
that accept enum enabled or disabled. This allows users to pass more convenient
schemy values like #t, #f, 'enabled, or 'disabled.
Parameters: (VALUE DISABLED-CONST ENABLED-CONST)
  - VALUE: Boolean, symbol, or integer state (`#t`, `#f`, `'enabled`, `'disabled`, or enum integer).
  - DISABLED-CONST: Integer protocol enum constant for the disabled state.
  - ENABLED-CONST: Integer protocol enum constant for the enabled state.
Returns integer enum constant (DISABLED-CONST or ENABLED-CONST), or #f if VALUE is invalid."
  (cond
   ((or (eq? value #t) (eq? value 'enabled))  enabled-const)
   ((or (eq? value #f) (eq? value 'disabled)) disabled-const)
   ((member value (list disabled-const enabled-const)) value)
   (else #f)))

(define (libinput-resolve-enum value alist)
  "Resolve symbol or integer VALUE against ALIST.
Parameters: (VALUE ALIST)
  - VALUE: Symbol or integer enum key or constant to resolve.
  - ALIST: Alist mapping symbol keys to integer enum constants.
Returns integer constant if found, or #f if VALUE is invalid."
  (cond
   ;; value symbol's integer enum if it's in alist
   ((symbol? value)
    (assq-ref alist value))
   ;; the integer value if it's in alist
   ((integer? value)
    (and (any (lambda (entry)
                (equal? (cdr entry) value))
              alist)
         value))
   (else #f)))

(define (%binary-handler key disabled-const enabled-const setter)
  "Build a lookup list for libinput binary handlers.
This will save us a lot of code when defining the libinput events and requests.
Parameters: (KEY DISABLED-CONST ENABLED-CONST SETTER)
  - KEY: Symbol option lookup key.
  - DISABLED-CONST: Integer enum for the disabled state.
  - ENABLED-CONST: Integer enum for the enabled state.
  - SETTER: Procedure `(proxy-device state)` that will be called in libinput.
Returns list `(KEY resolver SETTER)` for the option defined."
  (list key
        (lambda (val)
          (libinput-resolve-binary-state val
                                         disabled-const
                                         enabled-const))
        setter))

(define (%enum-handler key alist setter)
  "Build a lookup list for libinput enum handlers.
This will save us a lot of code when defining the libinput events and requests.
Parameters: (KEY ALIST SETTER)
  - KEY: Symbol option lookup key.
  - ALIST: Alist mapping symbol keys to integer enum.
  - SETTER: Procedure `(proxy-device enum)` that will be called in libinput.
Returns list `(KEY resolver SETTER)` for the option defined."
  (list key
        (lambda (val)
          (libinput-resolve-enum val alist))
        setter))

;; dispatch table: (key resolver setter) - from enum and binary handlers
(define %libinput-option-handlers
  (list
   ;; list of binary handlers
   ;; NOTE: actually all disabled are 0, and enabled are 1, it will be
   ;; much easier to apply this in binary-handler itself. I decided to
   ;; put it this way as this is how it's supposed to be.
   (%binary-handler 'tap *libinput-tap-disabled*
                    *libinput-tap-enabled* libinput-device-set-tap)
   (%binary-handler 'drag *libinput-drag-disabled*
                    *libinput-drag-enabled* libinput-device-set-drag)
   (%binary-handler 'natural-scroll *libinput-natural-scroll-disabled*
                    *libinput-natural-scroll-enabled* libinput-device-set-natural-scroll)
   (%binary-handler 'left-handed *libinput-left-handed-disabled*
                    *libinput-left-handed-enabled* libinput-device-set-left-handed)
   (%binary-handler 'middle-emulation *libinput-middle-emulation-disabled*
                    *libinput-middle-emulation-enabled* libinput-device-set-middle-emulation)
   (%binary-handler 'scroll-button-lock *libinput-scroll-button-lock-disabled*
                    *libinput-scroll-button-lock-enabled* libinput-device-set-scroll-button-lock)
   (%binary-handler 'dwt *libinput-dwt-disabled*
                    *libinput-dwt-enabled* libinput-device-set-dwt)
   (%binary-handler 'dwtp *libinput-dwtp-disabled*
                    *libinput-dwtp-enabled* libinput-device-set-dwtp)

   ;; list of enum handlers
   (%enum-handler 'send-events %send-events-modes
                  libinput-device-set-send-events)
   (%enum-handler 'tap-button-map %tap-button-maps
                  libinput-device-set-tap-button-map)
   (%enum-handler 'drag-lock %drag-lock-states
                  libinput-device-set-drag-lock)
   (%enum-handler 'three-finger-drag %three-finger-drag-states
                  libinput-device-set-three-finger-drag)
   (%enum-handler 'accel-profile *libinput-accel-profiles*
                  libinput-device-set-accel-profile)
   (%enum-handler 'click-method *libinput-click-methods*
                  libinput-device-set-click-method)
   (%enum-handler 'clickfinger-button-map %clickfinger-button-maps
                  libinput-device-set-clickfinger-button-map)
   (%enum-handler 'scroll-method %scroll-methods
                  libinput-device-set-scroll-method)

   ;; special case where resolver is identity to follow the dispatcher format
   ;; we want to pass the values as they are without resolving/handling them
   (list 'calibration-matrix identity libinput-device-set-calibration-matrix)
   (list 'accel-speed identity libinput-device-set-accel-speed)
   (list 'scroll-button identity libinput-device-set-scroll-button)
   (list 'rotation identity libinput-device-set-rotation)))

(define (libinput-normalize-accel-curves spec)
  "Validates SPEC and turns it into a list of validated acceleration curves.
Parameters: (SPEC)
  - SPEC: List of `(type step points)` curve specs (a single curve is accepted).
Returns list of `(type-enum step points)` lists, or #f if SPEC is invalid."
  ;; we will ensure that the spec is a non-empty list
  (and (list? spec)
       (pair? spec)
       ;; looping through the specs, if first spec is a list, then we have
       ;; a list of list, otherwise we have a single spec passed, we will
       ;; wrap it in a list to normalize curves
       (let ((curves (if (pair? (car spec)) spec (list spec))))
         ;; now simply loop over all curves and validate them
         (let loop ((rest curves) (acc '()))
           (if (null? rest)
               (reverse acc)
               (match (car rest)
                 ;; match against the 3 expected list values and ensure each
                 ;; value is valid, type is valid symbol/enum, step is float,
                 ;; and points are a list
                 ((raw-type step points)
                  (let ((accel-type (libinput-resolve-enum raw-type %accel-types)))
                    (and accel-type
                         (real? step) (finite? step) (> step 0)
                         (list? points) (pair? points)
                         (every (lambda (p) (and (real? p) (finite? p))) points)
                         (loop (cdr rest)
                               (cons (list accel-type step points) acc)))))
                 (_ #f)))))))

(define (libinput-apply-accel-points! libinput-proxy spec)
  "Create and apply a custom accel config.
Parameters: (LIBINPUT-PROXY SPEC)
  - LIBINPUT-PROXY: Pointer to river_libinput_device_v1 proxy.
  - SPEC: List specifying one `(type step points)` curve or a list of curves.
Returns pointer to new `river_libinput_accel_config_v1` proxy on success, or #f on error."
  (and-let* (((valid-pointer? libinput-proxy))
             ((valid-pointer? *libinput-config*))
             ;; validate the curves spec, will return #f if invalid
             (curves (libinput-normalize-accel-curves spec))
             (accel-proxy (libinput-config-create-accel-config
                           *libinput-config*
                           *libinput-accel-profile-custom*)))
    (let* ((dev (find (lambda (d)
                        (equal? (input-device-libinput-proxy d) libinput-proxy))
                      *input-device-states*))
           (current-accel-proxy (and dev (input-device-accel-config dev))))
      ;; if the device currently has acceleration config, destroy it
      (when (valid-pointer? current-accel-proxy)
        (libinput-accel-config-destroy current-accel-proxy))
      ;; for each curve which is a 3-element list, we pass it to set-points to
      ;; configure the accel-proxy to have these curves added
      (for-each (lambda (curve)
                  (apply libinput-accel-config-set-points accel-proxy curve))
                curves)
      ;; we will have to switch to custom profile as curve points are only applied there
      (libinput-device-set-accel-profile libinput-proxy *libinput-accel-profile-custom*)
      (libinput-device-apply-accel-config libinput-proxy accel-proxy)
      (when dev
        (input-device-accel-config-set! dev accel-proxy))
      accel-proxy)))

(define (libinput-apply-option! libinput-proxy key value)
  "Apply a single river_libinput_device_v1 option KEY with VALUE to device.
Parameters: (LIBINPUT-PROXY KEY VALUE)
  - LIBINPUT-PROXY: Pointer to river_libinput_device_v1 proxy.
  - KEY: Symbol libinput option name.
  - VALUE: Boolean, symbol, integer, float, or list option value to apply.
Returns #t if the option was dispatched, or #f if invalid."
  (and-let* (((valid-pointer? libinput-proxy))
             (entry (assq key %libinput-option-handlers))
             (resolved ((cadr entry) value)))
    (and ((caddr entry) libinput-proxy resolved) #t)))

(define *libinput-property-hooks*
  (list
   (cons %libinput-device-send-events-support-hook          'send-events-support)
   (cons %libinput-device-send-events-current-hook          'send-events)
   (cons %libinput-device-tap-support-hook                  'tap-support)
   (cons %libinput-device-tap-current-hook                  'tap)
   (cons %libinput-device-tap-button-map-current-hook       'tap-button-map)
   (cons %libinput-device-drag-current-hook                 'drag)
   (cons %libinput-device-drag-lock-current-hook            'drag-lock)
   (cons %libinput-device-three-finger-drag-support-hook    'three-finger-drag-support)
   (cons %libinput-device-three-finger-drag-current-hook    'three-finger-drag)
   (cons %libinput-device-calibration-matrix-support-hook   'calibration-matrix-support)
   (cons %libinput-device-calibration-matrix-current-hook   'calibration-matrix)
   (cons %libinput-device-accel-profiles-support-hook       'accel-profiles-support)
   (cons %libinput-device-accel-profile-current-hook        'accel-profile)
   (cons %libinput-device-accel-speed-current-hook          'accel-speed)
   (cons %libinput-device-natural-scroll-support-hook       'natural-scroll-support)
   (cons %libinput-device-natural-scroll-current-hook       'natural-scroll)
   (cons %libinput-device-left-handed-support-hook          'left-handed-support)
   (cons %libinput-device-left-handed-current-hook          'left-handed)
   (cons %libinput-device-click-method-support-hook         'click-method-support)
   (cons %libinput-device-click-method-current-hook         'click-method)
   (cons %libinput-device-clickfinger-button-map-current-hook 'clickfinger-button-map)
   (cons %libinput-device-middle-emulation-support-hook     'middle-emulation-support)
   (cons %libinput-device-middle-emulation-current-hook     'middle-emulation)
   (cons %libinput-device-scroll-method-support-hook        'scroll-method-support)
   (cons %libinput-device-scroll-method-current-hook        'scroll-method)
   (cons %libinput-device-scroll-button-current-hook        'scroll-button)
   (cons %libinput-device-scroll-button-lock-current-hook   'scroll-button-lock)
   (cons %libinput-device-dwt-support-hook                  'dwt-support)
   (cons %libinput-device-dwt-current-hook                  'dwt)
   (cons %libinput-device-dwtp-support-hook                 'dwtp-support)
   (cons %libinput-device-dwtp-current-hook                 'dwtp)
   (cons %libinput-device-rotation-support-hook             'rotation-support)
   (cons %libinput-device-rotation-current-hook             'rotation)))
