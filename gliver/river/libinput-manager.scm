;;; gliver/river/libinput-manager.scm --- Libinput configuration integration
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module manages libinput device configuration in river.
;;; It handles:
;;;   - Binding/unbinding protocol river_libinput_config_v1 global
;;;   - Tracking physical libinput devices
;;;   - Configuring pointer, touchpad, and tablet libinput settings
;;;
;;; This module implements the river interfaces (protocol river_libinput_config_v1):
;;;   - river_libinput_config_v1
;;;   - river_libinput_device_v1
;;;   - river_libinput_accel_config_v1
;;;   - river_libinput_result_v1
;;;
;;; NOTE: Most of these features are new to me, since I am a heavy keyboard
;;;       user, I am actually searching every term I don't think is clear/common
;;;       and documenting it next to each action, so some info may not be correct.

(define-module (gliver river libinput-manager)
  #:use-module (ice-9 format)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2)
  #:use-module (system foreign)
  #:use-module (gliver river connector)
  #:use-module (gliver wayland client)
  #:use-module (gliver wayland gen river-libinput-config-v1)
  #:use-module (gliver core-base)
  #:declarative? #f
  #:export (
            *libinput-config*
            *libinput-devices*
            *libinput-accel-configs*
            *libinput-results*
            *libinput-config-listener*
            *libinput-device-listener*
            *libinput-result-listener*
            *libinput-accel-type-fallback*
            *libinput-accel-type-motion*
            *libinput-accel-type-scroll*
            *libinput-send-events-enabled*
            *libinput-send-events-disabled*
            *libinput-send-events-disabled-on-external-mouse*
            *libinput-tap-disabled*
            *libinput-tap-enabled*
            *libinput-tap-button-map-lrm*
            *libinput-tap-button-map-lmr*
            *libinput-drag-disabled*
            *libinput-drag-enabled*
            *libinput-drag-lock-disabled*
            *libinput-drag-lock-enabled-timeout*
            *libinput-drag-lock-enabled-sticky*
            *libinput-three-finger-drag-disabled*
            *libinput-three-finger-drag-enabled-3fg*
            *libinput-three-finger-drag-enabled-4fg*
            *libinput-accel-profile-none*
            *libinput-accel-profile-flat*
            *libinput-accel-profile-adaptive*
            *libinput-accel-profile-custom*
            *libinput-natural-scroll-disabled*
            *libinput-natural-scroll-enabled*
            *libinput-left-handed-disabled*
            *libinput-left-handed-enabled*
            *libinput-click-method-none*
            *libinput-click-method-button-areas*
            *libinput-click-method-clickfinger*
            *libinput-clickfinger-button-map-lrm*
            *libinput-clickfinger-button-map-lmr*
            *libinput-middle-emulation-disabled*
            *libinput-middle-emulation-enabled*
            *libinput-scroll-method-no-scroll*
            *libinput-scroll-method-two-finger*
            *libinput-scroll-method-edge*
            *libinput-scroll-method-on-button-down*
            *libinput-scroll-button-lock-disabled*
            *libinput-scroll-button-lock-enabled*
            *libinput-dwt-disabled*
            *libinput-dwt-enabled*
            *libinput-dwtp-disabled*
            *libinput-dwtp-enabled*
            libinput-config-on-globals-bind
            libinput-config-on-globals-unbind
            libinput-config-on-globals-verify
            libinput-config-on-listeners-attach
            libinput-config-stop
            libinput-config-destroy
            libinput-config-create-accel-config
            libinput-config-on-finished
            libinput-config-on-libinput-device
            libinput-accel-config-destroy
            libinput-accel-config-set-points
            libinput-result-destroy
            libinput-result-on-success
            libinput-result-on-unsupported
            libinput-result-on-invalid
            libinput-device-destroy
            libinput-device-set-send-events
            libinput-device-set-tap
            libinput-device-set-tap-button-map
            libinput-device-set-drag
            libinput-device-set-drag-lock
            libinput-device-set-three-finger-drag
            libinput-device-set-calibration-matrix
            libinput-device-set-accel-profile
            libinput-device-set-accel-speed
            libinput-device-apply-accel-config
            libinput-device-set-natural-scroll
            libinput-device-set-left-handed
            libinput-device-set-click-method
            libinput-device-set-clickfinger-button-map
            libinput-device-set-middle-emulation
            libinput-device-set-scroll-method
            libinput-device-set-scroll-button
            libinput-device-set-scroll-button-lock
            libinput-device-set-dwt
            libinput-device-set-dwtp
            libinput-device-set-rotation
            libinput-device-on-removed
            libinput-device-on-input-device
            libinput-device-on-send-events-support
            libinput-device-on-send-events-default
            libinput-device-on-send-events-current
            libinput-device-on-tap-support
            libinput-device-on-tap-default
            libinput-device-on-tap-current
            libinput-device-on-tap-button-map-default
            libinput-device-on-tap-button-map-current
            libinput-device-on-drag-default
            libinput-device-on-drag-current
            libinput-device-on-drag-lock-default
            libinput-device-on-drag-lock-current
            libinput-device-on-three-finger-drag-support
            libinput-device-on-three-finger-drag-default
            libinput-device-on-three-finger-drag-current
            libinput-device-on-calibration-matrix-support
            libinput-device-on-calibration-matrix-default
            libinput-device-on-calibration-matrix-current
            libinput-device-on-accel-profiles-support
            libinput-device-on-accel-profile-default
            libinput-device-on-accel-profile-current
            libinput-device-on-accel-speed-default
            libinput-device-on-accel-speed-current
            libinput-device-on-natural-scroll-support
            libinput-device-on-natural-scroll-default
            libinput-device-on-natural-scroll-current
            libinput-device-on-left-handed-support
            libinput-device-on-left-handed-default
            libinput-device-on-left-handed-current
            libinput-device-on-click-method-support
            libinput-device-on-click-method-default
            libinput-device-on-click-method-current
            libinput-device-on-clickfinger-button-map-default
            libinput-device-on-clickfinger-button-map-current
            libinput-device-on-middle-emulation-support
            libinput-device-on-middle-emulation-default
            libinput-device-on-middle-emulation-current
            libinput-device-on-scroll-method-support
            libinput-device-on-scroll-method-default
            libinput-device-on-scroll-method-current
            libinput-device-on-scroll-button-default
            libinput-device-on-scroll-button-current
            libinput-device-on-scroll-button-lock-default
            libinput-device-on-scroll-button-lock-current
            libinput-device-on-dwt-support
            libinput-device-on-dwt-default
            libinput-device-on-dwt-current
            libinput-device-on-dwtp-support
            libinput-device-on-dwtp-default
            libinput-device-on-dwtp-current
            libinput-device-on-rotation-support
            libinput-device-on-rotation-default
            libinput-device-on-rotation-current
))

;;; global state
(define-var *libinput-config* %null-pointer
            "Proxy for river_libinput_config_v1.")
(define-var *libinput-devices* '()
            "List of river_libinput_device_v1 proxies for tracking.")
(define-var *libinput-accel-configs* '()
            "List of river_libinput_accel_config_v1 proxies for tracking.")
(define-var *libinput-results* '()
            "List of pending river_libinput_result_v1 proxies for tracking.")

(define-var *libinput-config-listener* #f
            "Shared Wayland listener for river_libinput_config_v1 events.")
(define-var *libinput-device-listener* #f
            "Shared Wayland listener for river_libinput_device_v1 events.")
(define-var *libinput-result-listener* #f
            "Shared Wayland listener for river_libinput_result_v1 events.")

;;; protocol constants/enums
(define *libinput-accel-type-fallback*
  RIVER_LIBINPUT_ACCEL_CONFIG_V1_ACCEL_TYPE_FALLBACK)
(define *libinput-accel-type-motion*
  RIVER_LIBINPUT_ACCEL_CONFIG_V1_ACCEL_TYPE_MOTION)
(define *libinput-accel-type-scroll*
  RIVER_LIBINPUT_ACCEL_CONFIG_V1_ACCEL_TYPE_SCROLL)

(define *libinput-send-events-enabled*
  RIVER_LIBINPUT_DEVICE_V1_SEND_EVENTS_MODES_ENABLED)
(define *libinput-send-events-disabled*
  RIVER_LIBINPUT_DEVICE_V1_SEND_EVENTS_MODES_DISABLED)
(define *libinput-send-events-disabled-on-external-mouse*
  RIVER_LIBINPUT_DEVICE_V1_SEND_EVENTS_MODES_DISABLED_ON_EXTERNAL_MOUSE)

(define *libinput-tap-disabled* RIVER_LIBINPUT_DEVICE_V1_TAP_STATE_DISABLED)
(define *libinput-tap-enabled* RIVER_LIBINPUT_DEVICE_V1_TAP_STATE_ENABLED)

(define *libinput-tap-button-map-lrm* RIVER_LIBINPUT_DEVICE_V1_TAP_BUTTON_MAP_LRM)
(define *libinput-tap-button-map-lmr* RIVER_LIBINPUT_DEVICE_V1_TAP_BUTTON_MAP_LMR)

(define *libinput-drag-disabled* RIVER_LIBINPUT_DEVICE_V1_DRAG_STATE_DISABLED)
(define *libinput-drag-enabled* RIVER_LIBINPUT_DEVICE_V1_DRAG_STATE_ENABLED)

(define *libinput-drag-lock-disabled*
  RIVER_LIBINPUT_DEVICE_V1_DRAG_LOCK_STATE_DISABLED)
(define *libinput-drag-lock-enabled-timeout*
  RIVER_LIBINPUT_DEVICE_V1_DRAG_LOCK_STATE_ENABLED_TIMEOUT)
(define *libinput-drag-lock-enabled-sticky*
  RIVER_LIBINPUT_DEVICE_V1_DRAG_LOCK_STATE_ENABLED_STICKY)

(define *libinput-three-finger-drag-disabled*
  RIVER_LIBINPUT_DEVICE_V1_THREE_FINGER_DRAG_STATE_DISABLED)
(define *libinput-three-finger-drag-enabled-3fg*
  RIVER_LIBINPUT_DEVICE_V1_THREE_FINGER_DRAG_STATE_ENABLED_3FG)
(define *libinput-three-finger-drag-enabled-4fg*
  RIVER_LIBINPUT_DEVICE_V1_THREE_FINGER_DRAG_STATE_ENABLED_4FG)

(define *libinput-accel-profile-none*
  RIVER_LIBINPUT_DEVICE_V1_ACCEL_PROFILE_NONE)
(define *libinput-accel-profile-flat*
  RIVER_LIBINPUT_DEVICE_V1_ACCEL_PROFILE_FLAT)
(define *libinput-accel-profile-adaptive*
  RIVER_LIBINPUT_DEVICE_V1_ACCEL_PROFILE_ADAPTIVE)
(define *libinput-accel-profile-custom*
  RIVER_LIBINPUT_DEVICE_V1_ACCEL_PROFILE_CUSTOM)

(define *libinput-natural-scroll-disabled*
  RIVER_LIBINPUT_DEVICE_V1_NATURAL_SCROLL_STATE_DISABLED)
(define *libinput-natural-scroll-enabled*
  RIVER_LIBINPUT_DEVICE_V1_NATURAL_SCROLL_STATE_ENABLED)

(define *libinput-left-handed-disabled*
  RIVER_LIBINPUT_DEVICE_V1_LEFT_HANDED_STATE_DISABLED)
(define *libinput-left-handed-enabled*
  RIVER_LIBINPUT_DEVICE_V1_LEFT_HANDED_STATE_ENABLED)

(define *libinput-click-method-none*
  RIVER_LIBINPUT_DEVICE_V1_CLICK_METHOD_NONE)
(define *libinput-click-method-button-areas*
  RIVER_LIBINPUT_DEVICE_V1_CLICK_METHOD_BUTTON_AREAS)
(define *libinput-click-method-clickfinger*
  RIVER_LIBINPUT_DEVICE_V1_CLICK_METHOD_CLICKFINGER)

(define *libinput-clickfinger-button-map-lrm*
  RIVER_LIBINPUT_DEVICE_V1_CLICKFINGER_BUTTON_MAP_LRM)
(define *libinput-clickfinger-button-map-lmr*
  RIVER_LIBINPUT_DEVICE_V1_CLICKFINGER_BUTTON_MAP_LMR)

(define *libinput-middle-emulation-disabled*
  RIVER_LIBINPUT_DEVICE_V1_MIDDLE_EMULATION_STATE_DISABLED)
(define *libinput-middle-emulation-enabled*
  RIVER_LIBINPUT_DEVICE_V1_MIDDLE_EMULATION_STATE_ENABLED)

(define *libinput-scroll-method-no-scroll*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_METHOD_NO_SCROLL)
(define *libinput-scroll-method-two-finger*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_METHOD_TWO_FINGER)
(define *libinput-scroll-method-edge*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_METHOD_EDGE)
(define *libinput-scroll-method-on-button-down*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_METHOD_ON_BUTTON_DOWN)

(define *libinput-scroll-button-lock-disabled*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_BUTTON_LOCK_STATE_DISABLED)
(define *libinput-scroll-button-lock-enabled*
  RIVER_LIBINPUT_DEVICE_V1_SCROLL_BUTTON_LOCK_STATE_ENABLED)

(define *libinput-dwt-disabled* RIVER_LIBINPUT_DEVICE_V1_DWT_STATE_DISABLED)
(define *libinput-dwt-enabled* RIVER_LIBINPUT_DEVICE_V1_DWT_STATE_ENABLED)

(define *libinput-dwtp-disabled* RIVER_LIBINPUT_DEVICE_V1_DWTP_STATE_DISABLED)
(define *libinput-dwtp-enabled* RIVER_LIBINPUT_DEVICE_V1_DWTP_STATE_ENABLED)

;;; internal helpers
;;; encoding wl-array functions for double and float
(define (%make-wl-array element-size element-setter values)
  "Allocate a temporary Wayland wl_array struct populated with VALUES.
Parameters: (ELEMENT-SIZE ELEMENT-SETTER VALUES)
  - ELEMENT-SIZE: Integer size of each element in bytes.
  - ELEMENT-SETTER: Procedure `(bytevector offset value)` writing one element.
  - VALUES: List of real numbers to encode into the array.
Returns pair `(pointer . (data-bytevector . array-bytevector))`"
  (let* ((count            (length values))
         (byte-length      (* count element-size))
         ;; actual data, each element value
         (data-bytevector  (make-bytevector byte-length 0))
         ;; size_t will be 8 on 64-bit and 4 on 32-bit
         (size-t-bytes     (sizeof size_t))
         ;; {size, alloc, *data} that's why data size + 2 of size_t
         (array-bytevector (make-bytevector (+ (* 2 size-t-bytes)
                                               (sizeof '*)) 0)))
    ;; fill the data-bytevector using provided element setter on each value
    (let loop ((index 0) (remaining values))
      (when (pair? remaining)
        (element-setter data-bytevector
                        (* index element-size)
                        (exact->inexact (car remaining)))
        (loop (1+ index) (cdr remaining))))
    ;; size: fill array-bytevector with the size of data-bytevector
    (bytevector-uint-set! array-bytevector 0 byte-length
                          (native-endianness) size-t-bytes)
    ;; alloc: it's the same, this is only needed if we will append (pre-alloc)
    (bytevector-uint-set! array-bytevector size-t-bytes byte-length
                          (native-endianness) size-t-bytes)
    ;; write the pointer-address of the data-bytevector
    (bytevector-uint-set! array-bytevector (* 2 size-t-bytes)
                          (if (zero? byte-length)
                              0
                              (pointer-address
                               (bytevector->pointer data-bytevector)))
                          ;; yup, size of pointer is most likely size of size_t
                          ;; keep pointer size as it seems some archs have it different
                          (native-endianness) (sizeof '*))
    ;; we really just need the pointer, it's dangerous however to
    ;; skip returning the array buffer as gc might clean them
    (cons (bytevector->pointer array-bytevector)
          (cons data-bytevector array-bytevector))))

(define (%make-wl-array-float values)
  "Allocate a Wayland wl_array struct of 32-bit floats.
Parameters: (VALUES)
  - VALUES: List of real numbers to encode.
Returns pair `(pointer . (data-bytevector . array-bytevector))`"
  (%make-wl-array (sizeof float)
                  bytevector-ieee-single-native-set!
                  values))

(define (%make-wl-array-double values)
  "Allocate a Wayland wl_array struct of 64-bit doubles.
Parameters: (VALUES)
  - VALUES: List of real numbers to encode.
Returns pair `(pointer . (data-bytevector . array-bytevector))`"
  (%make-wl-array (sizeof double)
                  bytevector-ieee-double-native-set!
                  values))

;; decoding wl-array functions for double
(define (%wl-array->list array-ptr element-size element-reader)
  "Decode a Wayland wl_array pointer into a list of elements using ELEMENT-READER.
Parameters: (ARRAY-PTR ELEMENT-SIZE ELEMENT-READER)
  - ARRAY-PTR: Pointer to struct wl_array.
  - ELEMENT-SIZE: Integer size of each element in bytes.
  - ELEMENT-READER: Procedure `(bytevector offset)` reading one element.
Returns list of decoded elements, or '() if ARRAY-PTR is invalid or empty."
  (if (not (valid-pointer? array-ptr))
      '()
      ;; size_t will be 8 on 64-bit and 4 on 32-bit
      (let* ((size-t-bytes (sizeof size_t))
             ;; {size, alloc, *data} header layout -> 2 * size_t + pointer size
             (header-bytevector (pointer->bytevector array-ptr
                                                     (+ (* 2 size-t-bytes) (sizeof '*))))
             ;; size: byte length of the packed array payload (offset 0)
             (byte-length (bytevector-uint-ref header-bytevector 0
                                               (native-endianness) size-t-bytes))
             ;; *data: pointer address to the payload (after size and alloc)
             (data-address (bytevector-uint-ref header-bytevector (* 2 size-t-bytes)
                                                (native-endianness) (sizeof '*))))
        ;; return if empty, null data pointer, or payload isn't a multiple of element-size
        (if (or (zero? byte-length)
                (zero? data-address)
                (not (zero? (modulo byte-length element-size))))
            '()
            ;; otherwise, wrap the raw data pointer as a bytevector of byte-length bytes
            (let* ((data-bytevector (pointer->bytevector (make-pointer data-address)
                                                         byte-length))
                   (count (/ byte-length element-size)))
              ;; read each element using provided element-reader and restore order
              (let loop ((index 0) (elements '()))
                (if (= index count)
                    (reverse elements)
                    (loop (1+ index)
                          (cons (element-reader data-bytevector (* index element-size))
                                elements)))))))))

(define (%wl-array->double array-ptr)
  "Decode a single double from a Wayland wl_array pointer.
NOTE: this is not the proper way to decode wl-array since it has to return a list.
      However, in libinput, the expected return type is a single double. Wayland
      doesn't support double type, so it encodes a single double in wl-array.
Parameters: (ARRAY-PTR)
  - ARRAY-PTR: Pointer to struct wl_array containing an 64-bit double.
Returns decoded double number, or #f if ARRAY-PTR is invalid or empty."
  (let ((values (%wl-array->list array-ptr (sizeof double)
                                 bytevector-ieee-double-native-ref)))
    (and (pair? values) (car values))))

(define (%libinput-register-result! proxy-result)
  "Attach the shared result listener and track PROXY-RESULT if valid.
This the main result type of most operations to keep the protocol async.
Parameters: (PROXY-RESULT)
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy.
Returns PROXY-RESULT pointer, or #f if PROXY-RESULT is invalid."
  (and (valid-pointer? proxy-result)
       (begin
         (when *libinput-result-listener*
           (wl-proxy-add-listener proxy-result *libinput-result-listener* %null-pointer))
         (set! *libinput-results* (cons proxy-result *libinput-results*))
         proxy-result)))

;;; lifecycle hooks
(define (libinput-config-on-globals-bind registry protocol-name object-id version)
  "Bind river_libinput_config_v1 global interface from REGISTRY.
Matches PROTOCOL-NAME against `RIVER_LIBINPUT_CONFIG_V1_NAME` and binds OBJECT-ID
Parameters: (REGISTRY PROTOCOL-NAME OBJECT-ID VERSION)
  - REGISTRY: Pointer to wl_registry proxy.
  - PROTOCOL-NAME: String interface name.
  - OBJECT-ID: Integer Wayland object ID.
  - VERSION: Integer maximum interface version supported by compositor."
  (when (string=? protocol-name RIVER_LIBINPUT_CONFIG_V1_NAME)
    (log-info "Binding ~a..." protocol-name)
    (set! *libinput-config*
          (gliver-wl-registry-bind registry object-id
                                   *river-libinput-config-v1-interface*
                                   (min version 1)))))

(define (libinput-config-on-globals-unbind)
  "Unbind/destroy the libinput config manager and all associated objects."
  ;; destroy pending result proxies
  (for-each (lambda (proxy)
              (libinput-result-destroy proxy))
            *libinput-results*)

  ;; destroy active accel configs
  (for-each (lambda (proxy)
              (libinput-accel-config-destroy proxy))
            *libinput-accel-configs*)

  ;; destroy active libinput devices
  (for-each (lambda (proxy)
              (libinput-device-destroy proxy))
            *libinput-devices*)

  (when (valid-pointer? *libinput-config*)
    (libinput-config-stop *libinput-config*)))

(define (libinput-config-on-globals-verify)
  "Verify the libinput config global was bound.
Note: libinput config is optional per the protocol spec (unavailable when running
nested or headless without hardware access), so we only warn."
  (unless (valid-pointer? *libinput-config*)
    (log-warn "river_libinput_config_v1 not available, libinput device configuration disabled")))

(define (libinput-config-on-listeners-attach)
  "Create the shared listeners for libinput config, device, and result events."
  ;; create listener for river_libinput_result_v1 events
  (set! *libinput-result-listener*
        (make-river-libinput-result-v1-listener
         libinput-result-on-success
         libinput-result-on-unsupported
         libinput-result-on-invalid))

  ;; create listener for river_libinput_device_v1 events
  (set! *libinput-device-listener*
        (make-river-libinput-device-v1-listener
         libinput-device-on-removed
         libinput-device-on-input-device
         libinput-device-on-send-events-support
         libinput-device-on-send-events-default
         libinput-device-on-send-events-current
         libinput-device-on-tap-support
         libinput-device-on-tap-default
         libinput-device-on-tap-current
         libinput-device-on-tap-button-map-default
         libinput-device-on-tap-button-map-current
         libinput-device-on-drag-default
         libinput-device-on-drag-current
         libinput-device-on-drag-lock-default
         libinput-device-on-drag-lock-current
         libinput-device-on-three-finger-drag-support
         libinput-device-on-three-finger-drag-default
         libinput-device-on-three-finger-drag-current
         libinput-device-on-calibration-matrix-support
         libinput-device-on-calibration-matrix-default
         libinput-device-on-calibration-matrix-current
         libinput-device-on-accel-profiles-support
         libinput-device-on-accel-profile-default
         libinput-device-on-accel-profile-current
         libinput-device-on-accel-speed-default
         libinput-device-on-accel-speed-current
         libinput-device-on-natural-scroll-support
         libinput-device-on-natural-scroll-default
         libinput-device-on-natural-scroll-current
         libinput-device-on-left-handed-support
         libinput-device-on-left-handed-default
         libinput-device-on-left-handed-current
         libinput-device-on-click-method-support
         libinput-device-on-click-method-default
         libinput-device-on-click-method-current
         libinput-device-on-clickfinger-button-map-default
         libinput-device-on-clickfinger-button-map-current
         libinput-device-on-middle-emulation-support
         libinput-device-on-middle-emulation-default
         libinput-device-on-middle-emulation-current
         libinput-device-on-scroll-method-support
         libinput-device-on-scroll-method-default
         libinput-device-on-scroll-method-current
         libinput-device-on-scroll-button-default
         libinput-device-on-scroll-button-current
         libinput-device-on-scroll-button-lock-default
         libinput-device-on-scroll-button-lock-current
         libinput-device-on-dwt-support
         libinput-device-on-dwt-default
         libinput-device-on-dwt-current
         libinput-device-on-dwtp-support
         libinput-device-on-dwtp-default
         libinput-device-on-dwtp-current
         libinput-device-on-rotation-support
         libinput-device-on-rotation-default
         libinput-device-on-rotation-current))

  ;; create listener for river_libinput_config_v1 events
  (set! *libinput-config-listener*
        (make-river-libinput-config-v1-listener
         libinput-config-on-finished
         libinput-config-on-libinput-device))

  ;; attach listener to river_libinput_config_v1 global proxy
  (when (valid-pointer? *libinput-config*)
    (wl-proxy-add-listener *libinput-config* *libinput-config-listener* %null-pointer)))

;;; libinput config requests
(define (libinput-config-stop proxy-config)
  "Stop receiving events on river_libinput_config_v1 proxy object.
The client must wait for a river_libinput_config_v1.finished event before
destroying this object. It is a protocol error to destroy before stopping.
Parameters: (PROXY-CONFIG)
  - PROXY-CONFIG: Pointer to river_libinput_config_v1 proxy."
  (when (and (valid-pointer? proxy-config)
             (equal? *libinput-config* proxy-config))
    (when *log-river-calls*
      (log-debug "Stopping libinput config proxy: ~a" proxy-config))
    (river-libinput-config-v1-stop proxy-config)))

(define (libinput-config-destroy proxy-config)
  "Destroy river_libinput_config_v1 proxy object, this means everything was
cleared from client side and the server should also clear everything.
NOTE: This should only be called after the finished event has been received.
      and is called automatically when needed.
Parameters: (PROXY-CONFIG)
  - PROXY-CONFIG: Pointer to river_libinput_config_v1 proxy."
  (when (and (valid-pointer? proxy-config)
             (equal? *libinput-config* proxy-config))
    (when *log-river-calls*
      (log-debug "Destroying libinput config proxy: ~a" proxy-config))
    (river-libinput-config-v1-destroy proxy-config)
    (set! *libinput-config* %null-pointer)))

(define (libinput-config-create-accel-config proxy-config profile)
  "Create a new river_libinput_accel_config_v1 for acceleration PROFILE.
This defines the acceleration of the pointer
    flat: moving mouse will always move cursor a fixed position
    adaptive: moving mouse will move cursor based on speed
    custom: custom defined acceleration curves
Parameters: (PROXY-CONFIG PROFILE)
  - PROXY-CONFIG: Pointer to river_libinput_config_v1 proxy.
  - PROFILE: Integer accel_profile enum (*libinput-accel-profile-*).
Returns river_libinput_accel_config_v1 proxy pointer or #f."
  (and-let* (((valid-pointer? proxy-config))
             ((equal? *libinput-config* proxy-config))
             ((member profile (list *libinput-accel-profile-none*
                                    *libinput-accel-profile-flat*
                                    *libinput-accel-profile-adaptive*
                                    *libinput-accel-profile-custom*)))
             (proxy-accel (river-libinput-config-v1-create-accel-config
                           proxy-config profile))
             ((valid-pointer? proxy-accel)))
    (when *log-river-calls*
      (log-debug "Creating accel config on ~a with profile ~a"
                 proxy-config profile))
    (set! *libinput-accel-configs*
          (cons proxy-accel *libinput-accel-configs*))
    proxy-accel))

;;; libinput config events
(define (libinput-config-on-finished data proxy-config)
  "Invoked when river indicates that it will no further send events
on river_libinput_config_v1. The client should destroy the object.
Parameters: (DATA PROXY-CONFIG)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-CONFIG: Pointer to river_libinput_config_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput config finished: ~a" proxy-config))
  (gliver-hook-run! %libinput-config-finished-hook data proxy-config)
  (libinput-config-destroy proxy-config))

(define (libinput-config-on-libinput-device data proxy-config proxy-device)
  "Invoked when a new libinput device is advertised by compositor.
Parameters: (DATA PROXY-CONFIG PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-CONFIG: Pointer to river_libinput_config_v1 proxy.
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy."
  (when *log-river-calls*
    (log-debug "New libinput device received: ~a" proxy-device))
  (when (valid-pointer? proxy-device)
    ;; attach shared device listener to receive libinput device events
    (when *libinput-device-listener*
      (wl-proxy-add-listener proxy-device *libinput-device-listener* %null-pointer))
    ;; track the newly created libinput device proxy
    (set! *libinput-devices* (cons proxy-device *libinput-devices*))
    (gliver-hook-run! %libinput-config-device-created-hook
                      data proxy-config proxy-device)))

;;; libinput accel config requests
(define (libinput-accel-config-destroy proxy-accel)
  "Destroy river_libinput_accel_config_v1 proxy object and untrack it.
Parameters: (PROXY-ACCEL)
  - PROXY-ACCEL: Pointer to river_libinput_accel_config_v1 proxy."
  (when (and (valid-pointer? proxy-accel)
             (member proxy-accel *libinput-accel-configs*))
    (when *log-river-calls*
      (log-debug "Destroying libinput accel config proxy: ~a" proxy-accel))
    (river-libinput-accel-config-v1-destroy proxy-accel)
    (set! *libinput-accel-configs*
          (delete proxy-accel *libinput-accel-configs*))))

(define (libinput-accel-config-set-points proxy-accel type step points)
  "Define a custom acceleration function for movement TYPE on PROXY-ACCEL.
NOTE: based on the docs, this seems to only be applicable on
      when acceleration config is set to custom (not adaptive/flat)
Parameters: (PROXY-ACCEL TYPE STEP POINTS)
  - PROXY-ACCEL: Pointer to river_libinput_accel_config_v1 proxy.
  - TYPE: Integer accel_type enum (*libinput-accel-type-*).
  - STEP: Double step distance between points.
  - POINTS: List of doubles defining the acceleration curve.
Returns river_libinput_result_v1 proxy pointer or #f."
  (and-let* (((valid-pointer? proxy-accel))
             ((member proxy-accel *libinput-accel-configs*))
             ((member type (list *libinput-accel-type-fallback*
                                 *libinput-accel-type-motion*
                                 *libinput-accel-type-scroll*)))
             ((real? step))
             ((list? points))
             ((every real? points))
             ;; both step and points should be wl_array to send them
             ;; check %make-wl-array, it returns a list where car is wl_array
             (step-array (%make-wl-array-double (list step)))
             (points-array (%make-wl-array-double points)))
    (when *log-river-calls*
      (log-debug "Setting accel config ~a points: type=~a step=~a points=~a"
                 proxy-accel type step points))
    (let ((proxy-result (%libinput-register-result!
                         (river-libinput-accel-config-v1-set-points
                          proxy-accel type (car step-array) (car points-array)))))
      ;; this is to tell guile we are using this, don't gc
      (identity (cons step-array points-array))
      proxy-result)))

;;; libinput result requests & events
(define (libinput-result-destroy proxy-result)
  "Destroy river_libinput_result_v1 proxy object and untrack it.
Parameters: (PROXY-RESULT)
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (when (and (valid-pointer? proxy-result)
             (member proxy-result *libinput-results*))
    (when *log-river-calls*
      (log-debug "Destroying libinput result proxy: ~a" proxy-result))
    (wl-proxy-destroy proxy-result)
    (set! *libinput-results*
          (delete proxy-result *libinput-results*))))

(define (libinput-result-on-success data proxy-result)
  "Invoked when a libinput configuration request was successfully applied.
Parameters: (DATA PROXY-RESULT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput config result succeeded: ~a" proxy-result))
  (gliver-hook-run! %libinput-result-success-hook data proxy-result)
  (libinput-result-destroy proxy-result))

(define (libinput-result-on-unsupported data proxy-result)
  "Invoked when a libinput configuration request is unsupported by the device.
Parameters: (DATA PROXY-RESULT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput config result unsupported: ~a" proxy-result))
  (gliver-hook-run! %libinput-result-unsupported-hook data proxy-result)
  (libinput-result-destroy proxy-result))

(define (libinput-result-on-invalid data proxy-result)
  "Invoked when a libinput configuration request is invalid and was ignored.
Parameters: (DATA PROXY-RESULT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-RESULT: Pointer to river_libinput_result_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput config result invalid: ~a" proxy-result))
  (gliver-hook-run! %libinput-result-invalid-hook data proxy-result)
  (libinput-result-destroy proxy-result))

;;; libinput device requests
;;; this is the main interface in the protocol and in consists of
;;; so many requests and events
(define (libinput-device-destroy proxy-device)
  "Destroy river_libinput_device_v1 proxy object, this means everything was
cleared from client side and the server should also clear everything.
Parameters: (PROXY-DEVICE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy."
  (when (and (valid-pointer? proxy-device)
             (member proxy-device *libinput-devices*))
    (when *log-river-calls*
      (log-debug "Destroying libinput device proxy: ~a" proxy-device))
    (river-libinput-device-v1-destroy proxy-device)
    (set! *libinput-devices*
          (delete proxy-device *libinput-devices*))))

(define (libinput-device-set-send-events proxy-device mode)
  "Set send events mode for the libinput device.
This is basically a disable option, I don't know if it only disables
the touchpad without disabling its button or not.
Parameters: (PROXY-DEVICE MODE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MODE: Integer send_events_modes enum (*libinput-send-events-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member mode (list *libinput-send-events-enabled*
                          *libinput-send-events-disabled*
                          *libinput-send-events-disabled-on-external-mouse*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a send-events mode to ~a"
                      proxy-device mode))
         (%libinput-register-result!
          (river-libinput-device-v1-set-send-events proxy-device mode)))))

(define (libinput-device-set-tap proxy-device state)
  "Enable or disable tap-to-click for the libinput device.
This is just to enable/disable, use `libinput-device-set-tap-button-map`
for more behavior control.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer tap_state enum (*libinput-tap-disabled* or *libinput-tap-enabled*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-tap-disabled*
                           *libinput-tap-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a tap state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-tap proxy-device state)))))

(define (libinput-device-set-tap-button-map proxy-device button-map)
  "Set tap-to-click button map for the libinput device.
lrm is left, right, middle (1 tap = left, 2 = right, 3=middle).
lmr is left, middle, right.
Parameters: (PROXY-DEVICE BUTTON-MAP)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer tap_button_map enum (*libinput-tap-button-map-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member button-map (list *libinput-tap-button-map-lrm*
                                *libinput-tap-button-map-lmr*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a tap button map to ~a"
                      proxy-device button-map))
         (%libinput-register-result!
          (river-libinput-device-v1-set-tap-button-map proxy-device button-map)))))

(define (libinput-device-set-drag proxy-device state)
  "Set tap-and-drag state for the libinput device.
This allows users to drag a window or file (similar to hold and drag in mouse).
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_state enum (*libinput-drag-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-drag-disabled*
                           *libinput-drag-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a drag state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-drag proxy-device state)))))

(define (libinput-device-set-drag-lock proxy-device state)
  "Set drag lock state during tapping for the libinput device.
This allows users to lift their finger during tap-and-drag if they quickly
tab again to continue their drag.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_lock_state enum (*libinput-drag-lock-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-drag-lock-disabled*
                           *libinput-drag-lock-enabled-timeout*
                           *libinput-drag-lock-enabled-sticky*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a drag-lock state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-drag-lock proxy-device state)))))

(define (libinput-device-set-three-finger-drag proxy-device state)
  "Set three-finger drag state for the libinput device.
TODO: This is something to do with the three finger drag gesture which is usually
      the gesture to switch workspaces, not sure why there is an option for four fingers
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer three_finger_drag_state enum (*libinput-three-finger-drag-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-three-finger-drag-disabled*
                           *libinput-three-finger-drag-enabled-3fg*
                           *libinput-three-finger-drag-enabled-4fg*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a three-finger drag state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-three-finger-drag proxy-device state)))))

(define (libinput-device-set-calibration-matrix proxy-device matrix)
  "Set calibration matrix for the libinput device.
TODO: Not well documented, seems like it's needed for some devices when misconfigured
      probably won't be used for now but it's availed for the sake of completeness.
Parameters: (PROXY-DEVICE MATRIX)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MATRIX: List of 6 real numbers representing the calibration matrix.
Returns river_libinput_result_v1 proxy pointer or #f."
  (and-let* (((valid-pointer? proxy-device))
             ((member proxy-device *libinput-devices*))
             ((list? matrix))
             ((= (length matrix) 6))
             ((every real? matrix))
             (matrix-array (%make-wl-array-float matrix)))
    (when *log-river-calls*
      (log-debug "Setting libinput device ~a calibration matrix to ~a"
                 proxy-device matrix))
    (let ((proxy-result (%libinput-register-result!
                         (river-libinput-device-v1-set-calibration-matrix
                          proxy-device (car matrix-array)))))
      ;; arrays always used with identity so guile doesn't gc
      (identity matrix-array)
      proxy-result)))

(define (libinput-device-set-accel-profile proxy-device profile)
  "Set pointer acceleration profile for the libinput device.
Parameters: (PROXY-DEVICE PROFILE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROFILE: Integer accel_profile enum (*libinput-accel-profile-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member profile (list *libinput-accel-profile-none*
                             *libinput-accel-profile-flat*
                             *libinput-accel-profile-adaptive*
                             *libinput-accel-profile-custom*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a accel profile to ~a"
                      proxy-device profile))
         (%libinput-register-result!
          (river-libinput-device-v1-set-accel-profile proxy-device profile)))))

(define (libinput-device-set-accel-speed proxy-device speed)
  "Set pointer acceleration speed for the libinput device.
It seems like this is acceleration speed (not just speed).
Depending on the device, can be between -1 (slowest), 0 (default), 1 (fastest)
Parameters: (PROXY-DEVICE SPEED)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SPEED: Real number acceleration speed in range [-1, 1].
Returns river_libinput_result_v1 proxy pointer or #f."
  (and-let* (((valid-pointer? proxy-device))
             ((member proxy-device *libinput-devices*))
             ((real? speed))
             ((<= -1 speed 1))
             (speed-array (%make-wl-array-double (list speed))))
    (when *log-river-calls*
      (log-debug "Setting libinput device ~a accel speed to ~a"
                 proxy-device speed))
    (let ((proxy-result (%libinput-register-result!
                         (river-libinput-device-v1-set-accel-speed
                          proxy-device (car speed-array)))))
      (identity speed-array)
      proxy-result)))

(define (libinput-device-apply-accel-config proxy-device proxy-accel)
  "Apply a custom acceleration config PROXY-ACCEL to the libinput device.
The proxy acceleration must be created already and points are set via
`libinput-accel-config-set-points`.
Parameters: (PROXY-DEVICE PROXY-ACCEL)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROXY-ACCEL: Pointer to river_libinput_accel_config_v1 proxy.
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (valid-pointer? proxy-accel)
       (member proxy-accel *libinput-accel-configs*)
       (begin
         (when *log-river-calls*
           (log-debug "Applying accel config to libinput device ~a: ~a"
                      proxy-device proxy-accel))
         (%libinput-register-result!
          (river-libinput-device-v1-apply-accel-config proxy-device proxy-accel)))))

(define (libinput-device-set-natural-scroll proxy-device state)
  "Set natural scroll state for the libinput device.
Disabled: swiping fingers down moves the scrollbar down.
Enabled: inverts the above.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer natural_scroll_state enum (*libinput-natural-scroll-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-natural-scroll-disabled*
                           *libinput-natural-scroll-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a natural scroll state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-natural-scroll proxy-device state)))))

(define (libinput-device-set-left-handed proxy-device state)
  "Set left-handed mode state for the libinput device.
This will swap left and right mouse buttons when enabled.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer left_handed_state enum (*libinput-left-handed-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-left-handed-disabled*
                           *libinput-left-handed-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a left-handed state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-left-handed proxy-device state)))))

(define (libinput-device-set-click-method proxy-device method)
  "Set click method for the libinput device.
Seems related to some software click emulation, so based on area of click
like bottom-left this will be a left click, or based on click-finger which
translates a 1 finger click into left, 2 into right, and 3 into middle
Parameters: (PROXY-DEVICE METHOD)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer click_method enum (*libinput-click-method-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member method (list *libinput-click-method-none*
                            *libinput-click-method-button-areas*
                            *libinput-click-method-clickfinger*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a click method to ~a"
                      proxy-device method))
         (%libinput-register-result!
          (river-libinput-device-v1-set-click-method proxy-device method)))))

(define (libinput-device-set-clickfinger-button-map proxy-device button-map)
  "Set clickfinger button map for the libinput device.
LRM - left, right, middle.
LMR: left, middle, right.
This maps finger click to buttons.
Parameters: (PROXY-DEVICE BUTTON-MAP)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer clickfinger_button_map enum (*libinput-clickfinger-button-map-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member button-map (list *libinput-clickfinger-button-map-lrm*
                                *libinput-clickfinger-button-map-lmr*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a clickfinger button map to ~a"
                      proxy-device button-map))
         (%libinput-register-result!
          (river-libinput-device-v1-set-clickfinger-button-map proxy-device button-map)))))

(define (libinput-device-set-middle-emulation proxy-device state)
  "Set middle mouse button emulation state for the libinput device.
When enabled, pressing the left and right buttons of the mouse emulates middle.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer middle_emulation_state enum (*libinput-middle-emulation-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-middle-emulation-disabled*
                           *libinput-middle-emulation-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a middle emulation state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-middle-emulation proxy-device state)))))

(define (libinput-device-set-scroll-method proxy-device method)
  "Set scroll method for the libinput device.
no-scroll: disables gesture scrolling
two-finger: scrolls with two fingers scrolling up or down
edge one: finger moving to a direction in any edge (even bottom for horizontal)
on-button-down: seems like with a button press, see libinput-device-set-scroll-button
Parameters: (PROXY-DEVICE METHOD)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer scroll_method enum (*libinput-scroll-method-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member method (list *libinput-scroll-method-no-scroll*
                            *libinput-scroll-method-two-finger*
                            *libinput-scroll-method-edge*
                            *libinput-scroll-method-on-button-down*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a scroll method to ~a"
                      proxy-device method))
         (%libinput-register-result!
          (river-libinput-device-v1-set-scroll-method proxy-device method)))))

(define (libinput-device-set-scroll-button proxy-device button)
  "Set scroll button for on-button-down scrolling on the libinput device.
This will only work with on-button-down libinput-device-set-scroll-method
button is commonly 274 (middle), could be also 272 (left), 273 (right)
NOTE: left and right shouldn't be used here, middle is similar behavior to browsers
Parameters: (PROXY-DEVICE BUTTON)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON: Integer Linux evdev button code (uint32 >= 0).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (integer? button)
       (<= 0 button #xffffffff)
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a scroll button to ~a"
                      proxy-device button))
         (%libinput-register-result!
          (river-libinput-device-v1-set-scroll-button proxy-device button)))))

(define (libinput-device-set-scroll-button-lock proxy-device state)
  "Set scroll button lock state for the libinput device.
This means the scroll-button defined will become a toggle scroll button
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer scroll_button_lock_state enum (*libinput-scroll-button-lock-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-scroll-button-lock-disabled*
                           *libinput-scroll-button-lock-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a scroll button lock state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-scroll-button-lock proxy-device state)))))

(define (libinput-device-set-dwt proxy-device state)
  "Set disable-while-typing state for the libinput device.
Disable touchpad pointer movement and tap clicking while typing.
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwt_state enum (*libinput-dwt-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-dwt-disabled*
                           *libinput-dwt-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a dwt state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-dwt proxy-device state)))))

(define (libinput-device-set-dwtp proxy-device state)
  "Set disable-while-trackpointing state for the libinput device.
Disable touchpad pointer movement and tap clicking while using trackpoint
Parameters: (PROXY-DEVICE STATE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwtp_state enum (*libinput-dwtp-*).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (member state (list *libinput-dwtp-disabled*
                           *libinput-dwtp-enabled*))
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a dwtp state to ~a"
                      proxy-device state))
         (%libinput-register-result!
          (river-libinput-device-v1-set-dwtp proxy-device state)))))

(define (libinput-device-set-rotation proxy-device angle)
  "Set rotation angle in degrees clockwise off the neutral position.
Maybe useful in some trackball.
Angle must be in the range [0-360).
Parameters: (PROXY-DEVICE ANGLE)
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - ANGLE: Integer rotation angle in degrees [0, 360).
Returns river_libinput_result_v1 proxy pointer or #f."
  (and (valid-pointer? proxy-device)
       (member proxy-device *libinput-devices*)
       (integer? angle)
       (<= 0 angle)
       (< angle 360)
       (begin
         (when *log-river-calls*
           (log-debug "Setting libinput device ~a rotation angle to ~a"
                      proxy-device angle))
         (%libinput-register-result!
          (river-libinput-device-v1-set-rotation proxy-device angle)))))

;;; libinput device events
(define (libinput-device-on-removed data proxy-device)
  "Invoked when a libinput device is removed from compositor.
Parameters: (DATA PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput device removed: ~a" proxy-device))
  (gliver-hook-run! %libinput-device-removed-hook data proxy-device)
  (libinput-device-destroy proxy-device))

(define (libinput-device-on-input-device data proxy-device proxy-input-device)
  "Invoked with the device discovery.
Parameters: (DATA PROXY-DEVICE PROXY-INPUT-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROXY-INPUT-DEVICE: Pointer to river_input_device_v1 proxy."
  (when *log-river-calls*
    (log-debug "Libinput device ~a input_device: ~a"
               proxy-device proxy-input-device))
  (gliver-hook-run! %libinput-device-input-device-hook
                    data proxy-device proxy-input-device))

(define (libinput-device-on-send-events-support data proxy-device modes)
  "Invoked with the device discovery.
Parameters: (DATA PROXY-DEVICE MODES)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MODES: Integer bitmask of send_events_modes."
  (when *log-river-calls*
    (log-debug "Libinput device ~a send_events_support: ~a"
               proxy-device modes))
  (gliver-hook-run! %libinput-device-send-events-support-hook
                    data proxy-device modes))

(define (libinput-device-on-send-events-default data proxy-device mode)
  "Invoked with the device discovery.
Parameters: (DATA PROXY-DEVICE MODE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MODE: Integer send_events_modes enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a send_events_default: ~a"
               proxy-device mode))
  (gliver-hook-run! %libinput-device-send-events-default-hook
                    data proxy-device mode))

(define (libinput-device-on-send-events-current data proxy-device mode)
  "Invoked when the current send-events mode is advertised or changed.
Change event would usually occur via `libinput-device-set-send-events`.
Parameters: (DATA PROXY-DEVICE MODE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MODE: Integer send_events_modes enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a send_events_current: ~a"
               proxy-device mode))
  (gliver-hook-run! %libinput-device-send-events-current-hook
                    data proxy-device mode))

(define (libinput-device-on-tap-support data proxy-device finger-count)
  "Invoked when tap-to-click/drag finger count support is advertised.
Parameters: (DATA PROXY-DEVICE FINGER-COUNT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - FINGER-COUNT: Integer supported finger count (0 if unsupported)."
  (when *log-river-calls*
    (log-debug "Libinput device ~a tap_support: ~a"
               proxy-device finger-count))
  (gliver-hook-run! %libinput-device-tap-support-hook
                    data proxy-device finger-count))

(define (libinput-device-on-tap-default data proxy-device state)
  "Invoked when the default tap-to-click state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer tap_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a tap_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-tap-default-hook
                    data proxy-device state))

(define (libinput-device-on-tap-current data proxy-device state)
  "Invoked when the current tap-to-click state is advertised or changed.
Change event would usually occur via `libinput-device-set-tap`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer tap_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a tap_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-tap-current-hook
                    data proxy-device state))

(define (libinput-device-on-tap-button-map-default data proxy-device button-map)
  "Invoked when the default tap-to-click button map is advertised (if supported).
Parameters: (DATA PROXY-DEVICE BUTTON-MAP)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer tap_button_map enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a tap_button_map_default: ~a"
               proxy-device button-map))
  (gliver-hook-run! %libinput-device-tap-button-map-default-hook
                    data proxy-device button-map))

(define (libinput-device-on-tap-button-map-current data proxy-device button-map)
  "Invoked when the current tap-to-click button map is advertised or changed.
Change event would usually occur via `libinput-device-set-tap-button-map`.
Parameters: (DATA PROXY-DEVICE BUTTON-MAP)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer tap_button_map enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a tap_button_map_current: ~a"
               proxy-device button-map))
  (gliver-hook-run! %libinput-device-tap-button-map-current-hook
                    data proxy-device button-map))

(define (libinput-device-on-drag-default data proxy-device state)
  "Invoked when the default tap-and-drag state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a drag_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-drag-default-hook
                    data proxy-device state))

(define (libinput-device-on-drag-current data proxy-device state)
  "Invoked when the current tap-and-drag state is advertised or changed.
Change event would usually occur via `libinput-device-set-drag`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a drag_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-drag-current-hook
                    data proxy-device state))

(define (libinput-device-on-drag-lock-default data proxy-device state)
  "Invoked when the default drag lock state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_lock_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a drag_lock_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-drag-lock-default-hook
                    data proxy-device state))

(define (libinput-device-on-drag-lock-current data proxy-device state)
  "Invoked when the current drag lock state is advertised or changed.
Change event would usually occur via `libinput-device-set-drag-lock`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer drag_lock_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a drag_lock_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-drag-lock-current-hook
                    data proxy-device state))

(define (libinput-device-on-three-finger-drag-support data proxy-device finger-count)
  "Invoked when drag finger count support is advertised.
Parameters: (DATA PROXY-DEVICE FINGER-COUNT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - FINGER-COUNT: Integer supported finger count (< 3 if unsupported)."
  (when *log-river-calls*
    (log-debug "Libinput device ~a three_finger_drag_support: ~a"
               proxy-device finger-count))
  (gliver-hook-run! %libinput-device-three-finger-drag-support-hook
                    data proxy-device finger-count))

(define (libinput-device-on-three-finger-drag-default data proxy-device state)
  "Invoked when the default drag finger state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer three_finger_drag_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a three_finger_drag_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-three-finger-drag-default-hook
                    data proxy-device state))

(define (libinput-device-on-three-finger-drag-current data proxy-device state)
  "Invoked when the current drag finger state is advertised or changed.
Change event would usually occur via `libinput-device-set-three-finger-drag`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer three_finger_drag_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a three_finger_drag_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-three-finger-drag-current-hook
                    data proxy-device state))

(define (libinput-device-on-calibration-matrix-support data proxy-device supported)
  "Invoked when calibration matrix support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a calibration_matrix_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-calibration-matrix-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-calibration-matrix-default data proxy-device matrix-ptr)
  "Invoked when the default calibration matrix is advertised (if supported).
Parameters: (DATA PROXY-DEVICE MATRIX-PTR)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MATRIX-PTR: Pointer to wl_array of 6 IEEE-754 32-bit floats."
  (let ((matrix (%wl-array->list matrix-ptr (sizeof float)
                                 bytevector-ieee-single-native-ref)))
    (when *log-river-calls*
      (log-debug "Libinput device ~a calibration_matrix_default: ~a"
                 proxy-device matrix))
    (gliver-hook-run! %libinput-device-calibration-matrix-default-hook
                      data proxy-device matrix)))

(define (libinput-device-on-calibration-matrix-current data proxy-device matrix-ptr)
  "Invoked when the current calibration matrix is advertised or changed.
Change event would usually occur via `libinput-device-set-calibration-matrix`.
Parameters: (DATA PROXY-DEVICE MATRIX-PTR)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - MATRIX-PTR: Pointer to wl_array of 6 IEEE-754 32-bit floats."
  (let ((matrix (%wl-array->list matrix-ptr (sizeof float)
                                 bytevector-ieee-single-native-ref)))
    (when *log-river-calls*
      (log-debug "Libinput device ~a calibration_matrix_current: ~a"
                 proxy-device matrix))
    (gliver-hook-run! %libinput-device-calibration-matrix-current-hook
                      data proxy-device matrix)))

(define (libinput-device-on-accel-profiles-support data proxy-device profiles)
  "Invoked when the supported acceleration profiles bitmask is advertised.
Parameters: (DATA PROXY-DEVICE PROFILES)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROFILES: Integer bitmask of accel_profiles."
  (when *log-river-calls*
    (log-debug "Libinput device ~a accel_profiles_support: ~a"
               proxy-device profiles))
  (gliver-hook-run! %libinput-device-accel-profiles-support-hook
                    data proxy-device profiles))

(define (libinput-device-on-accel-profile-default data proxy-device profile)
  "Invoked when the default acceleration profile is advertised.
Parameters: (DATA PROXY-DEVICE PROFILE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROFILE: Integer accel_profile enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a accel_profile_default: ~a"
               proxy-device profile))
  (gliver-hook-run! %libinput-device-accel-profile-default-hook
                    data proxy-device profile))

(define (libinput-device-on-accel-profile-current data proxy-device profile)
  "Invoked when the current acceleration profile is advertised or changed.
Change event would usually occur via `libinput-device-set-accel-profile`.
Parameters: (DATA PROXY-DEVICE PROFILE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - PROFILE: Integer accel_profile enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a accel_profile_current: ~a"
               proxy-device profile))
  (gliver-hook-run! %libinput-device-accel-profile-current-hook
                    data proxy-device profile))

(define (libinput-device-on-accel-speed-default data proxy-device speed-ptr)
  "Invoked when the default acceleration speed is advertised.
Parameters: (DATA PROXY-DEVICE SPEED-PTR)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SPEED-PTR: Pointer to wl_array containing an IEEE-754 64-bit double."
  (let ((speed (%wl-array->double speed-ptr)))
    (when *log-river-calls*
      (log-debug "Libinput device ~a accel_speed_default: ~a"
                 proxy-device speed))
    (gliver-hook-run! %libinput-device-accel-speed-default-hook
                      data proxy-device speed)))

(define (libinput-device-on-accel-speed-current data proxy-device speed-ptr)
  "Invoked when the current acceleration speed is advertised or changed.
Change event would usually occur via `libinput-device-set-accel-speed`.
Parameters: (DATA PROXY-DEVICE SPEED-PTR)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SPEED-PTR: Pointer to wl_array containing an IEEE-754 64-bit double."
  (let ((speed (%wl-array->double speed-ptr)))
    (when *log-river-calls*
      (log-debug "Libinput device ~a accel_speed_current: ~a"
                 proxy-device speed))
    (gliver-hook-run! %libinput-device-accel-speed-current-hook
                      data proxy-device speed)))

(define (libinput-device-on-natural-scroll-support data proxy-device supported)
  "Invoked when natural scroll support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a natural_scroll_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-natural-scroll-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-natural-scroll-default data proxy-device state)
  "Invoked when the default natural scroll state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer natural_scroll_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a natural_scroll_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-natural-scroll-default-hook
                    data proxy-device state))

(define (libinput-device-on-natural-scroll-current data proxy-device state)
  "Invoked when the current natural scroll state is advertised or changed.
Change event would usually occur via `libinput-device-set-natural-scroll`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer natural_scroll_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a natural_scroll_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-natural-scroll-current-hook
                    data proxy-device state))

(define (libinput-device-on-left-handed-support data proxy-device supported)
  "Invoked when left-handed mode support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a left_handed_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-left-handed-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-left-handed-default data proxy-device state)
  "Invoked when the default left-handed mode state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer left_handed_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a left_handed_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-left-handed-default-hook
                    data proxy-device state))

(define (libinput-device-on-left-handed-current data proxy-device state)
  "Invoked when the current left-handed mode state is advertised or changed.
Change event would usually occur via `libinput-device-set-left-handed`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer left_handed_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a left_handed_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-left-handed-current-hook
                    data proxy-device state))

(define (libinput-device-on-click-method-support data proxy-device methods)
  "Invoked when the supported click methods bitmask is advertised.
Parameters: (DATA PROXY-DEVICE METHODS)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHODS: Integer bitmask of click_methods."
  (when *log-river-calls*
    (log-debug "Libinput device ~a click_method_support: ~a"
               proxy-device methods))
  (gliver-hook-run! %libinput-device-click-method-support-hook
                    data proxy-device methods))

(define (libinput-device-on-click-method-default data proxy-device method)
  "Invoked when the default click method is advertised.
Parameters: (DATA PROXY-DEVICE METHOD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer click_method enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a click_method_default: ~a"
               proxy-device method))
  (gliver-hook-run! %libinput-device-click-method-default-hook
                    data proxy-device method))

(define (libinput-device-on-click-method-current data proxy-device method)
  "Invoked when the current click method is advertised or changed.
Change event would usually occur via `libinput-device-set-click-method`.
Parameters: (DATA PROXY-DEVICE METHOD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer click_method enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a click_method_current: ~a"
               proxy-device method))
  (gliver-hook-run! %libinput-device-click-method-current-hook
                    data proxy-device method))

(define (libinput-device-on-clickfinger-button-map-default data proxy-device button-map)
  "Invoked when the default clickfinger button map is advertised.
Parameters: (DATA PROXY-DEVICE BUTTON-MAP)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer clickfinger_button_map enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a clickfinger_button_map_default: ~a"
               proxy-device button-map))
  (gliver-hook-run! %libinput-device-clickfinger-button-map-default-hook
                    data proxy-device button-map))

(define (libinput-device-on-clickfinger-button-map-current data proxy-device button-map)
  "Invoked when the current clickfinger button map is advertised or changed.
Change event would usually occur via `libinput-device-set-clickfinger-button-map`.
Parameters: (DATA PROXY-DEVICE BUTTON-MAP)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON-MAP: Integer clickfinger_button_map enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a clickfinger_button_map_current: ~a"
               proxy-device button-map))
  (gliver-hook-run! %libinput-device-clickfinger-button-map-current-hook
                    data proxy-device button-map))

(define (libinput-device-on-middle-emulation-support data proxy-device supported)
  "Invoked when middle mouse button emulation support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a middle_emulation_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-middle-emulation-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-middle-emulation-default data proxy-device state)
  "Invoked when the default middle mouse button emulation state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer middle_emulation_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a middle_emulation_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-middle-emulation-default-hook
                    data proxy-device state))

(define (libinput-device-on-middle-emulation-current data proxy-device state)
  "Invoked when the current middle mouse button emulation state is advertised or changed.
Change event would usually occur via `libinput-device-set-middle-emulation`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer middle_emulation_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a middle_emulation_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-middle-emulation-current-hook
                    data proxy-device state))

(define (libinput-device-on-scroll-method-support data proxy-device methods)
  "Invoked when the supported scroll methods bitmask is advertised.
Parameters: (DATA PROXY-DEVICE METHODS)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHODS: Integer bitmask of scroll_methods."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_method_support: ~a"
               proxy-device methods))
  (gliver-hook-run! %libinput-device-scroll-method-support-hook
                    data proxy-device methods))

(define (libinput-device-on-scroll-method-default data proxy-device method)
  "Invoked when the default scroll method is advertised (if supported).
Parameters: (DATA PROXY-DEVICE METHOD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer scroll_method enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_method_default: ~a"
               proxy-device method))
  (gliver-hook-run! %libinput-device-scroll-method-default-hook
                    data proxy-device method))

(define (libinput-device-on-scroll-method-current data proxy-device method)
  "Invoked when the current scroll method is advertised or changed.
Change event would usually occur via `libinput-device-set-scroll-method`.
Parameters: (DATA PROXY-DEVICE METHOD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - METHOD: Integer scroll_method enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_method_current: ~a"
               proxy-device method))
  (gliver-hook-run! %libinput-device-scroll-method-current-hook
                    data proxy-device method))

(define (libinput-device-on-scroll-button-default data proxy-device button)
  "Invoked when the default scroll button is advertised (if supported).
Parameters: (DATA PROXY-DEVICE BUTTON)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON: Integer Linux evdev button code."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_button_default: ~a"
               proxy-device button))
  (gliver-hook-run! %libinput-device-scroll-button-default-hook
                    data proxy-device button))

(define (libinput-device-on-scroll-button-current data proxy-device button)
  "Invoked when the current scroll button is advertised or changed.
Change event would usually occur via `libinput-device-set-scroll-button`.
Parameters: (DATA PROXY-DEVICE BUTTON)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - BUTTON: Integer Linux evdev button code."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_button_current: ~a"
               proxy-device button))
  (gliver-hook-run! %libinput-device-scroll-button-current-hook
                    data proxy-device button))

(define (libinput-device-on-scroll-button-lock-default data proxy-device state)
  "Invoked when the default scroll button lock state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer scroll_button_lock_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_button_lock_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-scroll-button-lock-default-hook
                    data proxy-device state))

(define (libinput-device-on-scroll-button-lock-current data proxy-device state)
  "Invoked when the current scroll button lock state is advertised or changed.
Change event would usually occur via `libinput-device-set-scroll-button-lock`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer scroll_button_lock_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a scroll_button_lock_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-scroll-button-lock-current-hook
                    data proxy-device state))

(define (libinput-device-on-dwt-support data proxy-device supported)
  "Invoked when disable-while-typing support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a dwt_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-dwt-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-dwt-default data proxy-device state)
  "Invoked when the default disable-while-typing state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwt_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a dwt_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-dwt-default-hook
                    data proxy-device state))

(define (libinput-device-on-dwt-current data proxy-device state)
  "Invoked when the current disable-while-typing state is advertised or changed.
Change event would usually occur via `libinput-device-set-dwt`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwt_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a dwt_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-dwt-current-hook
                    data proxy-device state))

(define (libinput-device-on-dwtp-support data proxy-device supported)
  "Invoked when disable-while-trackpointing support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a dwtp_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-dwtp-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-dwtp-default data proxy-device state)
  "Invoked when the default disable-while-trackpointing state is advertised (if supported).
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwtp_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a dwtp_default: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-dwtp-default-hook
                    data proxy-device state))

(define (libinput-device-on-dwtp-current data proxy-device state)
  "Invoked when the current disable-while-trackpointing state is advertised or changed.
Change event would usually occur via `libinput-device-set-dwtp`.
Parameters: (DATA PROXY-DEVICE STATE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - STATE: Integer dwtp_state enum."
  (when *log-river-calls*
    (log-debug "Libinput device ~a dwtp_current: ~a"
               proxy-device state))
  (gliver-hook-run! %libinput-device-dwtp-current-hook
                    data proxy-device state))

(define (libinput-device-on-rotation-support data proxy-device supported)
  "Invoked when rotation support is advertised.
Parameters: (DATA PROXY-DEVICE SUPPORTED)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - SUPPORTED: Integer boolean (non-zero if supported, 0 if unsupported)."
  (let ((supported? (not (zero? supported))))
    (when *log-river-calls*
      (log-debug "Libinput device ~a rotation_support: ~a"
                 proxy-device supported?))
    (gliver-hook-run! %libinput-device-rotation-support-hook
                      data proxy-device supported?)))

(define (libinput-device-on-rotation-default data proxy-device angle)
  "Invoked when the default rotation angle is advertised (if supported).
Parameters: (DATA PROXY-DEVICE ANGLE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - ANGLE: Integer rotation angle in degrees [0, 360)."
  (when *log-river-calls*
    (log-debug "Libinput device ~a rotation_default: ~a"
               proxy-device angle))
  (gliver-hook-run! %libinput-device-rotation-default-hook
                    data proxy-device angle))

(define (libinput-device-on-rotation-current data proxy-device angle)
  "Invoked when the current rotation angle is advertised or changed.
Change event would usually occur via `libinput-device-set-rotation`.
Parameters: (DATA PROXY-DEVICE ANGLE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_libinput_device_v1 proxy.
  - ANGLE: Integer rotation angle in degrees [0, 360)."
  (when *log-river-calls*
    (log-debug "Libinput device ~a rotation_current: ~a"
               proxy-device angle))
  (gliver-hook-run! %libinput-device-rotation-current-hook
                    data proxy-device angle))

;; handle river initialization steps
(gliver-hook-add! *gliver-globals-bind-hook* 'libinput-config-on-globals-bind)
(gliver-hook-add! *gliver-globals-unbind-hook* 'libinput-config-on-globals-unbind)
(gliver-hook-add! *gliver-globals-verify-hook* 'libinput-config-on-globals-verify)
(gliver-hook-add! *gliver-listeners-attach-hook* 'libinput-config-on-listeners-attach)
