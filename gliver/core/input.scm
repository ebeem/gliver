;;; gliver/core/input.scm --- Input device configuration
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module manages input device configuration in Gliver.
;;; It handles:
;;;   - Looking up input devices by proxy, libinput proxy, name, regex, or type
;;;   - Configuring devices via global defaults or per-device rules

(define-module (gliver core input)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2)
  #:use-module (system foreign)
  #:use-module (gliver core-base)
  #:use-module (gliver core keyboard)
  #:use-module (gliver core libinput)
  #:use-module (gliver river connector)
  #:use-module (gliver river input-manager)
  #:use-module (gliver river libinput-manager)
  #:use-module (gliver wayland client)
  #:declarative? #f
  #:export (
            *input-scroll-factor*
            *input-send-events*
            *input-tap*
            *input-tap-button-map*
            *input-drag*
            *input-drag-lock*
            *input-three-finger-drag*
            *input-accel-profile*
            *input-accel-speed*
            *input-natural-scroll*
            *input-left-handed*
            *input-click-method*
            *input-clickfinger-button-map*
            *input-middle-emulation*
            *input-scroll-method*
            *input-scroll-button*
            *input-scroll-button-lock*
            *input-dwt*
            *input-dwtp*
            *input-rotation*
            *input-rules*
            input-device-libinput-property
            input-device-find-by-proxy
            input-device-find-by-libinput-proxy
            input-devices-find-by-name
            input-devices-find-by-type
            input-devices-find
            input-set!
            input-configure!
            input-rules-clear!
            input-apply-config!
            input-on-created
            input-on-removed
            input-on-type
            input-on-name
            input-on-libinput-device
            input-on-libinput-removed
            input-on-libinput-result-unsupported
            input-on-libinput-result-invalid
            input-on-startup
            input-on-config-loaded
))

;;; user configuration, global defaults are ?? / *unspecified* which leaves
;;; compositor default values unchanged, I think some values will be even input dependant
;;; the meaning of all of these variables is documented in libinput-manager and wiki
(define-var *input-scroll-factor* ??
            "Default scroll factor multiplier for pointer input devices.")
(define-var *input-send-events* ??
            "Default send-events mode ('enabled, 'disabled, 'disabled-on-external-mouse).")
(define-var *input-tap* ??
            "Default tap-to-click state (#t, #f).")
(define-var *input-tap-button-map* ??
            "Default tap button map ('lrm, 'lmr).")
(define-var *input-drag* ??
            "Default tap-and-drag state (#t, #f).")
(define-var *input-drag-lock* ??
            "Default drag-lock state ('disabled, 'timeout, 'sticky).")
(define-var *input-three-finger-drag* ??
            "Default three-finger drag state ('disabled, '3fg, '4fg).")
(define-var *input-accel-profile* ??
            "Default pointer acceleration profile ('none, 'flat, 'adaptive, 'custom).")
(define-var *input-accel-speed* ??
            "Default pointer acceleration speed in [-1, 1].")
(define-var *input-natural-scroll* ??
            "Default natural scroll state (#t/'enabled, #f/'disabled).")
(define-var *input-left-handed* ??
            "Default left-handed mode (#t/'enabled, #f/'disabled).")
(define-var *input-click-method* ??
            "Default click method ('none, 'button-areas, 'clickfinger).")
(define-var *input-clickfinger-button-map* ??
            "Default clickfinger button map ('lrm, 'lmr).")
(define-var *input-middle-emulation* ??
            "Default middle-button emulation (#t/'enabled, #f/'disabled).")
(define-var *input-scroll-method* ??
            "Default scroll method ('no-scroll, 'two-finger, 'edge, 'on-button-down).")
(define-var *input-scroll-button* ??
            "Default scroll button code (integer) for on-button-down scrolling.")
(define-var *input-scroll-button-lock* ??
            "Default scroll button lock (#t/'enabled, #f/'disabled).")
(define-var *input-dwt* ??
            "Default disable-while-typing (#t/'enabled, #f/'disabled).")
(define-var *input-dwtp* ??
            "Default disable-while-trackpointing (#t/'enabled, #f/'disabled).")
(define-var *input-rotation* ??
            "Default rotation angle in degrees [0, 360).")

;;; global state to track created objects
(define-var *input-rules* '()
            "Ordered list of target input rules ((target . options-alist) ...).")

(define (input-device-libinput-property device property-key)
  "Return the libinput property PROPERTY-KEY for DEVICE.
NOTE: this is not to be mixed with rules, what's returned here is the actual
      reported last property value registered from hooks, doesn't have to reflect
      what rules would do.
Parameters: (DEVICE PROPERTY-KEY)
  - DEVICE: <input-device-state> record.
  - PROPERTY-KEY: Symbol libinput property name.
    Returns property value if present, or ?? if DEVICE is invalid or PROPERTY-KEY is unset."
  (let ((property-entry (and (input-device-state? device)
                             (assq property-key (input-device-libinput-config device)))))
    (if property-entry (cdr property-entry) ??)))

(define (%resolve-input-type target)
  "Resolve TARGET to an input device type symbol.
Parameters: (TARGET)
  - TARGET: Symbol, integer type enum, or string device type name.
Returns symbol 'keyboard, 'pointer, 'touch, 'tablet, or 'unknown."
  (cond
   ;; return same target if it's one of the proper symbols
   ((memq target '(keyboard pointer touch tablet)) target)
   ;; if target is an integer, resolve it to symbol using type enum
   ((integer? target)
    (or (assv-ref `((,*input-device-type-keyboard* . keyboard)
                    (,*input-device-type-pointer*  . pointer)
                    (,*input-device-type-touch*    . touch)
                    (,*input-device-type-tablet*   . tablet))
                  target)
        'unknown))
   ;; if target is a string that matches a known symbol, return the symbol
   ((string? target)
    (or (find (lambda (type-symbol)
                (string-ci=? target (symbol->string type-symbol)))
              '(keyboard pointer touch tablet))
        'unknown))
   ;; otherwise return unknown
   (else 'unknown)))

(define (%input-devices-find-by-regexp pattern)
  "Find all input devices with a name that matches PATTERN.
This is used to later filter the input devices by name so it's possible
to configure multiple devices at once.
Parameters: (PATTERN)
  - PATTERN: <regexp> object or string POSIX regex.
Returns list of matching <input-device-state> records."
  (let ((compiled-regexp (cond
                          ;; if we already have regex, we use it
                          ((regexp? pattern) pattern)
                          ;; if we have a non-empty string, we make it a regex
                          ((and (string? pattern) (not (string-null? pattern)))
                           (catch #t
                             (lambda () (make-regexp pattern regexp/extended))
                             (lambda _ #f)))
                          (else #f))))
    (if compiled-regexp
        ;; filter the input device names against the regex
        (filter (lambda (device)
                  (let ((device-name (input-device-name device)))
                    (and (string? device-name)
                         (regexp-exec compiled-regexp device-name))))
                *input-device-states*)
        '())))

(define (input-device-find-by-proxy proxy)
  "Find an input device by its river_input_device_v1 PROXY.
Parameters: (PROXY)
  - PROXY: Pointer to river_input_device_v1 proxy.
Returns <input-device-state> record if found, or #f."
  (and (valid-pointer? proxy)
       (find (lambda (device)
               (equal? (input-device-proxy device) proxy))
             *input-device-states*)))

(define (input-device-find-by-libinput-proxy proxy)
  "Find an input device by its river_libinput_device_v1 PROXY.
Parameters: (PROXY)
  - PROXY: Pointer to river_libinput_device_v1 proxy.
Returns <input-device-state> record if found, or #f."
  (and (valid-pointer? proxy)
       (find (lambda (device)
               (equal? (input-device-libinput-proxy device) proxy))
             *input-device-states*)))

(define (input-devices-find-by-name name)
  "Find all input devices with name equals NAME.
NOTE: you could have multiple devices with the same name
Parameters: (NAME)
  - NAME: String exact device name.
Returns list of matching <input-device-state> records."
  (if (string? name)
      (filter (lambda (device)
                (let ((device-name (input-device-name device)))
                  (and (string? device-name)
                       (string=? device-name name))))
              *input-device-states*)
      '()))

(define (input-devices-find-by-type type)
  "Find all input devices matching device TYPE.
Parameters: (TYPE)
  - TYPE: Symbol, integer enum, or string device type.
Returns list of matching <input-device-state> records."
  ;; resolve will always return a symbol no matter what input type is
  (let ((resolved-type (%resolve-input-type type)))
    (if (not (eq? resolved-type 'unknown))
        (filter (lambda (device)
                  (eq? (input-device-type device) resolved-type))
                *input-device-states*)
        '())))

(define (input-devices-find target)
  "Find all input devices matching TARGET.
Parameters: (TARGET)
  - TARGET: <input-device-state> record, proxy, regexp, string name/regex, symbol type.
Returns list of matching <input-device-state> records."
  (cond
   ;; if it's a record and it's available, return it in a list
   ((input-device-state? target)
    (if (memq target *input-device-states*) (list target) '()))
   ;; if it's a pointer/proxy, find the matching device and return it in a list
   ((valid-pointer? target)
    (let ((device (input-device-find-by-proxy target)))
      (if device (list device) '())))
   ;; if it's a regexp, find matching devices and return them
   ((regexp? target)
    (%input-devices-find-by-regexp target))
   ((string? target)
    ;; if devices are found matching the exact name, return them
    (let ((devices-by-name (input-devices-find-by-name target)))
      (if (pair? devices-by-name)
          devices-by-name
          ;; if devices found matching the same type, return them
          (let ((resolved-type (%resolve-input-type target)))
            (if (not (eq? resolved-type 'unknown))
                (input-devices-find-by-type resolved-type)
                ;; otherwise, consider string a regexp and return matching
                (%input-devices-find-by-regexp target))))))
   (else
    ;; otherwise, could be a symbol, find matching types or return empty
    (let ((resolved-type (%resolve-input-type target)))
      (if (not (eq? resolved-type 'unknown))
          (input-devices-find-by-type resolved-type)
          '())))))

(define (%apply-map-to-output! device output)
  "Map device DEVICE to OUTPUT, or clear its output mapping.
Parameters: (DEVICE OUTPUT)
  - DEVICE: <input-device-state> record to configure.
  - OUTPUT: <output> record, string output name, or #f to clear.
Returns #t on success, #f on invalid device or unresolved output."
  (let* ((device-proxy (input-device-proxy device))
         ;; if we receive #f or null pointer, then intention is to clear
         (clear? (or (not output)
                     (and (pointer? output)
                          (null-pointer? output))))
         (output-record (and (not clear?)
                             (output-find output)))
         (wl-output (if clear?
                        %null-pointer
                        (and output-record (output-wl-output-proxy output-record)))))
    ;; if we don't have a valid device of valid output (except when clear), return #f
    (and (valid-pointer? device-proxy)
         (or clear? (and output-record (valid-pointer? wl-output)))
         ;; otherwise, map the device to the output (null when clear?)
         (begin
           (log-debug "Mapping input device ~a to output ~a"
                      device (if clear? 'none output-record))
           (input-device-map-to-output device-proxy wl-output)
           ;; update our stored state, ignore keyboards as this won't work on them
           (when (not (eq? (input-device-type device) 'keyboard))
             (input-device-output-set! device (and (not clear?) output-record)))
           #t))))

(define (%apply-map-to-rectangle! device x y width height)
  "Map DEVICE to the output rectangle at coordinates and size.
Parameters: (DEVICE X Y WIDTH HEIGHT)
  - DEVICE: <input-device-state> record to configure.
  - X: Integer X coordinate.
  - Y: Integer Y coordinate.
  - WIDTH: Integer rectangle width (0 clears mapping).
  - HEIGHT: Integer rectangle height (0 clears mapping).
Returns #t on success, #f on invalid device or geometry."
  (let ((device-proxy (input-device-proxy device)))
    (and (valid-pointer? device-proxy)
         (integer? x) (integer? y)
         (integer? width) (>= width 0)
         (integer? height) (>= height 0)
         ;; rectangle is #f if any of width or height is zero
         (let ((rectangle (if (or (zero? width)
                                  (zero? height))
                              #f
                              (list x y width height))))
           (log-debug "Mapping input device ~a to rectangle ~ax~a+(~a,~a)"
                      device width height x y)
           ;; map device to rectangle and update its state
           (input-device-map-to-rectangle device-proxy x y width height)
           (when (not (eq? (input-device-type device) 'keyboard))
             (input-device-rectangle-set! device rectangle))
           #t))))

(define (%apply-scroll-factor! device factor)
  "Set the pointer scroll factor on DEVICE.
Parameters: (DEVICE FACTOR)
  - DEVICE: <input-device-state> record to configure.
  - FACTOR: Float finite scroll factor multiplier.
Returns #t on success, #f on invalid device or factor."
  (let ((device-proxy (input-device-proxy device)))
    (and (valid-pointer? device-proxy)
         (real? factor) (finite? factor) (>= factor 0)
         (begin
           (log-debug "Setting input device ~a scroll factor to ~a" device factor)
           ;; set device scroll factor and update state
           (input-device-set-scroll-factor device-proxy (exact->inexact factor))
           (when (or (not (input-device-type device))
                     (eq? (input-device-type device) 'pointer))
             (input-device-scroll-factor-set! device factor))
           #t))))

(define (%apply-repeat-info! device options)
  "Set repeat-rate and repeat-delay from OPTIONS to keyboard DEVICE.
Parameters: (DEVICE OPTIONS)
  - DEVICE: <input-device-state> record to configure.
  - OPTIONS: Alist of `(option-symbol . value)` configuration entries.
Returns #t if repeat info was applied, #f if absent or invalid."
  (let ((repeat-rate-option (assq 'repeat-rate options))
        (repeat-delay-option (assq 'repeat-delay options))
        (device-proxy (input-device-proxy device)))
    (and (or repeat-rate-option repeat-delay-option)
         (valid-pointer? device-proxy)
         ;; repeat info and delay will be retrieved from options
         ;; if not found, the default global will be used
         (let ((repeat-rate (if repeat-rate-option
                                (cdr repeat-rate-option)
                                (or (input-device-repeat-rate device)
                                    *keyboard-repeat-rate*)))
               (repeat-delay (if repeat-delay-option
                                 (cdr repeat-delay-option)
                                 (or (input-device-repeat-delay device)
                                     *keyboard-repeat-delay*))))
           (and (integer? repeat-rate)
                (integer? repeat-delay)
                (>= repeat-rate 0)
                (>= repeat-delay 0)
                (begin
                  ;; apply repeat rate and delay and update the device state
                  (input-device-set-repeat-info device-proxy repeat-rate repeat-delay)
                  (when (or (not (input-device-type device))
                            (eq? (input-device-type device) 'keyboard))
                    (input-device-repeat-rate-set! device repeat-rate)
                    (input-device-repeat-delay-set! device repeat-delay))
                  #t))))))

(define (%apply-single-option! device option-key option-value)
  "Apply a single configuration option to DEVICE.
Parameters: (DEVICE OPTION-KEY OPTION-VALUE)
  - DEVICE: <input-device-state> record to configure.
  - OPTION-KEY: Symbol option key (`seat`, `scroll-factor`, `map-to-output`, etc.).
  - OPTION-VALUE: Value depending on option accepted type.
Returns #t if the option was applied, #f if invalid."
  (case option-key
    ;; for each of seat, scroll-factor, map-to-output, map-to-rectangle,
    ;; and access-points, validate input and handle the request
    ((seat)
     (and (valid-pointer? (input-device-proxy device))
          (string? option-value)
          (begin
            (input-device-assign-to-seat (input-device-proxy device) option-value)
            #t)))
    ((scroll-factor)
     (%apply-scroll-factor! device option-value))
    ((map-to-output)
     (%apply-map-to-output! device option-value))
    ((map-to-rectangle)
     (if (not option-value)
         (%apply-map-to-rectangle! device 0 0 0 0)
         (match option-value
           ((x y width height) (%apply-map-to-rectangle! device x y width height))
           (_ #f))))
    ((accel-points)
     (let ((accel-config-proxy (libinput-apply-accel-points!
                                (input-device-libinput-proxy device)
                                option-value)))
       (and accel-config-proxy
            (begin
              (input-device-accel-config-set! device accel-config-proxy)
              #t))))
    ((repeat-rate repeat-delay) #f)
    ;; anything else is considered a libinput option.
    ;; tap, drag, natural-scroll, left-handed, dwt, dwtp, click-method, etc.
    (else
     (libinput-apply-option! (input-device-libinput-proxy device) option-key option-value))))

(define (%apply-device-options! device options)
  "Apply an alist of configuration OPTIONS to DEVICE.
Parameters: (DEVICE OPTIONS)
  - DEVICE: <input-device-state> record to configure.
  - OPTIONS: Alist of (option-symbol . value) entries."
  ;; %apply-single-option! doesn't handle repeat-info, so call it here
  (%apply-repeat-info! device options)
  (for-each
   (lambda (option)
     (%apply-single-option! device (car option) (cdr option)))
   options))

(define (%global-options-for-device device)
  "Build an option alist applicable to DEVICE from global defaults.
NOTE: maybe it makes sense to combine keyboard options here as well?
Parameters: (DEVICE)
  - DEVICE: <input-device-state> record to inspect.
Returns alist of `(option-symbol . value)` pairs excluding `??` entries."
  (let* ((device-type (input-device-type device))
         (pointer-like? (memq device-type '(pointer touch tablet)))
         ;; we are only going to append the options that are meaningful for the device
         (candidate-options
          (append
           ;; for pointers, scroll factor
           (if (eq? device-type 'pointer)
               (list (cons 'scroll-factor *input-scroll-factor*))
               '())
           (list (cons 'send-events *input-send-events*))
           ;; for pointer-like (tablets, touchpads, and pointers)
           ;; options like drag, acceleration, dwt, etc.
           (if pointer-like?
               (list
                (cons 'tap *input-tap*)
                (cons 'tap-button-map *input-tap-button-map*)
                (cons 'drag *input-drag*)
                (cons 'drag-lock *input-drag-lock*)
                (cons 'three-finger-drag *input-three-finger-drag*)
                (cons 'accel-profile *input-accel-profile*)
                (cons 'accel-speed *input-accel-speed*)
                (cons 'natural-scroll *input-natural-scroll*)
                (cons 'left-handed *input-left-handed*)
                (cons 'click-method *input-click-method*)
                (cons 'clickfinger-button-map *input-clickfinger-button-map*)
                (cons 'middle-emulation *input-middle-emulation*)
                (cons 'scroll-method *input-scroll-method*)
                (cons 'scroll-button *input-scroll-button*)
                (cons 'scroll-button-lock *input-scroll-button-lock*)
                (cons 'dwt *input-dwt*)
                (cons 'dwtp *input-dwtp*)
                (cons 'rotation *input-rotation*))
               '()))))
    (filter (lambda (option)
              (not (unspecified? (cdr option))))
            candidate-options)))

(define (%merge-option-alists base overrides)
  "Merge OVERRIDES alist onto BASE alist, overrides will have priority.
Parameters: (BASE OVERRIDES)
  - BASE: Alist of `(option-symbol . value)` default entries.
  - OVERRIDES: Alist of `(option-symbol . value)` overriding entries.
Returns merged alist of `(option-symbol . value)` pairs."
  (fold (lambda (override-option merged-options)
          (let ((option-key (car override-option)))
            (append (remove (lambda (existing-option)
                              (eq? (car existing-option) option-key))
                            merged-options)
                    (list override-option))))
        base
        overrides))

(define (%effective-options-for-device device)
  "Return the effective configuration options for DEVICE.
The effective configuration will be the global defaults overrided by
user defined custom input-rules.
Parameters: (DEVICE)
  - DEVICE: <input-device-state> record to inspect.
Returns alist of merged `(option-symbol . value)` pairs."
  (fold (lambda (rule effective-options)
          (if (memq device (input-devices-find (car rule)))
              ;; get the option from input-rules if it exists
              (%merge-option-alists effective-options (cdr rule))
              effective-options))
        (%global-options-for-device device)
        *input-rules*))

(define (%apply-device-config! device)
  "Apply effective options to DEVICE.
Parameters: (DEVICE)
  - DEVICE: <input-device-state> record to configure."
  (let ((options (%effective-options-for-device device)))
    (when (pair? options)
      (%apply-device-options! device options))))

(define (input-set! target key value)
  "Apply a single configuration option KEY with VALUE immediately to devices matching TARGET.
Parameters: (TARGET KEY VALUE)
  - TARGET: <input-device-state> record, proxy, regexp, string name/regex, symbol type.
  - KEY: Symbol configuration option name.
  - VALUE: Boolean, symbol, integer, float, string, list, or pointer option value."
  (for-each (lambda (device)
              (%apply-device-options! device (list (cons key value))))
            (input-devices-find target)))

(define* (input-configure! target
                           #:key
                           (seat ??)
                           (repeat-rate ??)
                           (repeat-delay ??)
                           (scroll-factor ??)
                           (map-to-output ??)
                           (map-to-rectangle ??)
                           (send-events ??)
                           (tap ??)
                           (tap-button-map ??)
                           (drag ??)
                           (drag-lock ??)
                           (three-finger-drag ??)
                           (calibration-matrix ??)
                           (accel-profile ??)
                           (accel-speed ??)
                           (accel-points ??)
                           (natural-scroll ??)
                           (left-handed ??)
                           (click-method ??)
                           (clickfinger-button-map ??)
                           (middle-emulation ??)
                           (scroll-method ??)
                           (scroll-button ??)
                           (scroll-button-lock ??)
                           (dwt ??)
                           (dwtp ??)
                           (rotation ??))
  "Register an input rule for TARGET and apply it.
Options with value `??` (*unspecified*) are ignored.
Parameters: (TARGET #:KEY ...)
  - TARGET: <input-device-state> record, proxy, regexp, string name/regex, symbol type.
  - SEAT: String seat name.
  - REPEAT-RATE: Integer keyboard repeat rate (characters per second).
  - REPEAT-DELAY: Integer keyboard repeat delay in milliseconds.
  - SCROLL-FACTOR: Real/float pointer (e.g. mouse) scroll factor multiplier.
  - MAP-TO-OUTPUT: <output> record, output name string, output proxy, or #f to clear.
  - MAP-TO-RECTANGLE: List of integers `(x y width height)`, or #f to clear.
  - SEND-EVENTS: Symbol `'enabled`, `'disabled`, or `'disabled-on-external-mouse`.
  - TAP: Boolean to enable/disable tap click.
  - TAP-BUTTON-MAP: Symbol `'lrm` or `'lmr` for tap count actions.
  - DRAG: Boolean to allow dragging.
  - DRAG-LOCK: Symbol `'disabled`, `'timeout`, or `'sticky`.
  - THREE-FINGER-DRAG: Symbol `'disabled`, `'3fg`, or `'4fg`.
  - CALIBRATION-MATRIX: List of 6 real numbers.
  - ACCEL-PROFILE: Symbol `'none`, `'flat`, `'adaptive`, or `'custom`.
  - ACCEL-SPEED: Real/float number in [-1, 1] for acceleration of pointer.
  - ACCEL-POINTS: list of curve specs.
  - NATURAL-SCROLL: Boolean to enable/disable natural scrolling.
  - LEFT-HANDED: Boolean to enable/disable left hand mode (swap left and right buttons).
  - CLICK-METHOD: Symbol `'none`, `'button-areas`, or `'clickfinger`.
  - CLICKFINGER-BUTTON-MAP: Symbol `'lrm` or `'lmr`.
  - MIDDLE-EMULATION: Boolean to enable/disable middle button on left & right pressed
  - SCROLL-METHOD: Symbol `'no-scroll`, `'none`, `'two-finger`, `'edge`, or `'on-button-down`.
  - SCROLL-BUTTON: Integer evdev button code for scrolling.
  - SCROLL-BUTTON-LOCK: Boolean to make the scroll button a toggle button.
  - DWT: Boolean disable touchpad tapping while typing.
  - DWTP: Boolean disable touchpad while typing.
  - ROTATION: Integer rotation angle in degrees [0, 360)."
  (let ((options
         (filter (lambda (option) (not (unspecified? (cdr option))))
                 (list (cons 'seat seat)
                       (cons 'repeat-rate repeat-rate)
                       (cons 'repeat-delay repeat-delay)
                       (cons 'scroll-factor scroll-factor)
                       (cons 'map-to-output map-to-output)
                       (cons 'map-to-rectangle map-to-rectangle)
                       (cons 'send-events send-events)
                       (cons 'tap tap)
                       (cons 'tap-button-map tap-button-map)
                       (cons 'drag drag)
                       (cons 'drag-lock drag-lock)
                       (cons 'three-finger-drag three-finger-drag)
                       (cons 'calibration-matrix calibration-matrix)
                       (cons 'accel-profile accel-profile)
                       (cons 'accel-speed accel-speed)
                       (cons 'accel-points accel-points)
                       (cons 'natural-scroll natural-scroll)
                       (cons 'left-handed left-handed)
                       (cons 'click-method click-method)
                       (cons 'clickfinger-button-map clickfinger-button-map)
                       (cons 'middle-emulation middle-emulation)
                       (cons 'scroll-method scroll-method)
                       (cons 'scroll-button scroll-button)
                       (cons 'scroll-button-lock scroll-button-lock)
                       (cons 'dwt dwt)
                       (cons 'dwtp dwtp)
                       (cons 'rotation rotation)))))
    (when (pair? options)
      (let ((existing-rule (find (lambda (rule) (equal? (car rule) target))
                                 *input-rules*)))
        (if existing-rule
            (set-cdr! existing-rule (%merge-option-alists (cdr existing-rule) options))
            (set! *input-rules*
                  (append *input-rules* (list (cons target options)))))
        (for-each (lambda (device)
                    (%apply-device-options! device options))
                  (input-devices-find target))))))

(define (input-rules-clear!)
  "Clear all registered rules for all devices.
Parameters: None."
  (set! *input-rules* '()))

(define-command (input-apply-config!)
  "Apply global defaults and input-rules to all input devices.
Parameters: None."
  (for-each %apply-device-config!
            *input-device-states*))

;;; event handlers for river input events
(define (input-on-created data proxy-manager proxy-device)
  "Invoked when a new river_input_device_v1 is advertised.
Parameters: (DATA PROXY-MANAGER PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_input_manager_v1 proxy.
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy."
  (when (valid-pointer? proxy-device)
    (log-debug "New input device detected: ~a" proxy-device)
    ;; skip already tracked devices
    (unless (input-device-find-by-proxy proxy-device)
      (let ((device-state (make-input-device-state proxy-device #f #f #f #f #f)))
        (set! *input-device-states*
              (cons device-state *input-device-states*))
        ;; apply device config as a new device won't be configured
        (%apply-device-config! device-state)))))

(define (input-on-removed data proxy-device)
  "Invoked when river_input_device_v1 is removed from compositor.
Parameters: (DATA PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy."
  (log-debug "Input device removed: ~a" proxy-device)
  (and-let* ((device (input-device-find-by-proxy proxy-device))
             (accel-config (input-device-accel-config device))
             ((valid-pointer? accel-config)))
    (libinput-accel-config-destroy accel-config))
  (set! *input-device-states*
        (filter (lambda (device)
                  (not (equal? (input-device-proxy device) proxy-device)))
                *input-device-states*)))

(define (input-on-type data proxy-device type)
  "Invoked when the type of river_input_device_v1 is advertised.
Parameters: (DATA PROXY-DEVICE TYPE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.
  - TYPE: Integer river_input_device_v1 type enum."
  (let ((resolved-type (%resolve-input-type type))
        (device (input-device-find-by-proxy proxy-device)))
    (log-debug "Input device ~a type: ~a (~a)" proxy-device resolved-type type)
    (when device
      ;; we update the state and re-configure the device
      ;; because some rules may be applied based on the type
      (input-device-type-set! device resolved-type)
      (%apply-device-config! device))))

(define (input-on-name data proxy-device name)
  "Invoked when the name of river_input_device_v1 is advertised.
Parameters: (DATA PROXY-DEVICE NAME)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.
  - NAME: String or #f."
  (log-debug "Input device ~a name: ~a" proxy-device name)
  (let ((device (input-device-find-by-proxy proxy-device)))
    (when device
      ;; we update the state and re-configure the device
      ;; because some rules may be applied based on the name
      (input-device-name-set! device (and (string? name) name))
      (%apply-device-config! device))))

(define (input-on-libinput-device data proxy-libinput proxy-input-device)
  "Invoked when river_libinput_device_v1 is associated with river_input_device_v1.
Parameters: (DATA PROXY-LIBINPUT PROXY-INPUT-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LIBINPUT: Pointer to river_libinput_device_v1 proxy.
  - PROXY-INPUT-DEVICE: Pointer to river_input_device_v1 proxy."
  (when (and (valid-pointer? proxy-libinput)
             (valid-pointer? proxy-input-device))
    (and-let* ((device (input-device-find-by-proxy proxy-input-device)))
      (log-debug "Linked libinput device ~a to ~a" proxy-libinput device)
      (input-device-libinput-proxy-set! device proxy-libinput)
      (%apply-device-config! device))))

(define (input-on-libinput-removed data proxy-libinput)
  "Invoked when river_libinput_device_v1 is removed from compositor.
Parameters: (DATA PROXY-LIBINPUT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LIBINPUT: Pointer to river_libinput_device_v1 proxy."
  (and-let* ((device (input-device-find-by-libinput-proxy proxy-libinput)))
    (log-debug "Unlinked libinput device ~a from ~a" proxy-libinput device)
    (when (valid-pointer? (input-device-accel-config device))
      (libinput-accel-config-destroy (input-device-accel-config device))
      (input-device-accel-config-set! device #f))
    (input-device-libinput-proxy-set! device #f)))

(define (input-on-libinput-result-unsupported data proxy-result)
  "Log an unsupported libinput configuration.
Parameters: (DATA PROXY-RESULT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (log-debug "Libinput configuration unsupported by device: ~a" proxy-result))

(define (input-on-libinput-result-invalid data proxy-result)
  "Log an invalid libinput configuration.
Parameters: (DATA PROXY-RESULT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (log-warn "Libinput configuration rejected as invalid: ~a" proxy-result))

(define (%libinput-record-property! key proxy-libinput value)
  "Update device libinput state reported by libinput.
Parameters: (KEY PROXY-LIBINPUT VALUE)
  - KEY: Symbol libinput property name.
  - PROXY-LIBINPUT: Pointer to river_libinput_device_v1 proxy.
  - VALUE: Value depending on key type."
  (and-let* ((device (input-device-find-by-libinput-proxy proxy-libinput))
             (props (input-device-libinput-config device)))
    ;; override the key value with the new one received
    (input-device-libinput-config-set! device
                                       (assq-set! props key value))))

;; register hooks for each property available in `*libinput-property-hooks*`
(for-each (lambda (hook-entry)
            (let ((hook (car hook-entry))
                  (property-key (cdr hook-entry)))
              (gliver-hook-add! hook
                                (lambda (_data proxy-libinput value)
                                  (%libinput-record-property! property-key proxy-libinput value))
                                0)))
          *libinput-property-hooks*)

(define (input-on-startup)
  "Apply input configuration during startup.
Parameters: None."
  (input-apply-config!))

(define (input-on-config-loaded)
  "Re-apply input configuration when Gliver config is reloaded.
Parameters: None."
  (input-apply-config!))

;;; hook registration
(gliver-hook-add! %input-manager-device-created-hook 'input-on-created 0)
(gliver-hook-add! %input-device-removed-hook 'input-on-removed 0)
(gliver-hook-add! %input-device-type-hook 'input-on-type 0)
(gliver-hook-add! %input-device-name-hook 'input-on-name 0)
(gliver-hook-add! %libinput-device-input-device-hook 'input-on-libinput-device 0)
(gliver-hook-add! %libinput-device-removed-hook 'input-on-libinput-removed 0)
(gliver-hook-add! %libinput-result-unsupported-hook 'input-on-libinput-result-unsupported 0)
(gliver-hook-add! %libinput-result-invalid-hook 'input-on-libinput-result-invalid 0)
(gliver-hook-add! *startup-hook* 'input-on-startup 0)
(gliver-hook-add! *config-loaded-hook* 'input-on-config-loaded 0)
