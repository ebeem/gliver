;;; gliver/core/hooks.scm --- Hook system for Gliver
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module provides the central event-hook infrastructure for Gliver.
;;; It handles:
;;;  - Defining hooks with name and expected argument
;;;  - Registering callback functions and executing them in priority
;;;
;;; NOTE: perhaps it's cleaner to define hooks in their respective modules
;;; currently hooks are all defined in this module which acts like a centralized hub
;;; it may seem easy to just move them around, but guile not having a flat global
;;; namespace will not play well with this approach. get-var may help but it
;;; will make adding hooks ugly which I don't want to do

(define-module (gliver core hooks)
  #:use-module (srfi srfi-9)
  #:use-module (gliver core logs)
  #:use-module (gliver core helpers)
  #:declarative? #f
  #:export (
            <gliver-hook>
            %make-gliver-hook
            gliver-hook?
            gliver-hook-name
            gliver-hook-arity
            gliver-hook-functions
            set-gliver-hook-functions!
            make-gliver-hook
            %gliver-hook-add!
            gliver-hook-add!
            gliver-hook-remove!
            %gliver-hook-run
            gliver-hook-run!
            gliver-hook-run-strict!
            gliver-hook-clear!
            gliver-hook-empty?
            *gliver-globals-bind-hook*
            *gliver-globals-unbind-hook*
            *gliver-globals-verify-hook*
            *gliver-listeners-attach-hook*
            *manager-connected-hook*
            *manager-disconnected-hook*
            *manager-destroy-hook*
            *manager-manage-start-hook*
            *manager-render-start-hook*
            *manager-tick-hook*
            %manager-session-unlocked-hook
            %manager-session-locked-hook
            %window-created-hook
            *window-container-removed-hook*
            *window-container-added-hook*
            %window-destroyed-hook
            %window-size-hint-changed-hook
            %window-size-changed-hook
            %window-app-id-changed-hook
            %window-title-changed-hook
            %window-parent-changed-hook
            %window-decoration-hint-changed-hook
            %window-pointer-move-requested-hook
            %window-pointer-resize-requested-hook
            %window-menu-requested-hook
            %window-maximize-requested-hook
            %window-unmaximize-requested-hook
            %window-fullscreen-requested-hook
            %window-fullscreen-exit-requested-hook
            %window-minimize-requested-hook
            %window-pid-changed-hook
            %window-presentation-hint-changed-hook
            %window-identifier-changed-hook
            *window-created-hook*
            *window-container-moved-hook*
            *window-destroyed-hook*
            *window-focused-hook*
            *window-unfocused-hook*
            *window-place-hook*
            *window-float-hook*
            *window-unfloat-hook*
            *window-size-changed-hook*
            *window-size-hint-changed-hook*
            *window-app-id-changed-hook*
            *window-title-changed-hook*
            *window-decoration-hint-changed-hook*
            *window-pointer-move-requested-hook*
            *window-pointer-resize-requested-hook*
            *window-menu-requested-hook*
            *window-resize-start-hook*
            *window-resize-end-hook*
            *window-capabilities-changed-hook*
            *window-fullscreen-entered-hook*
            *window-fullscreen-exited-hook*
            *window-fullscreen-entered-informed-hook*
            *window-fullscreen-exited-informed-hook*
            *window-maximized-hook*
            *window-unmaximized-hook*
            *window-pid-changed-hook*
            *window-parent-changed-hook*
            *window-presentation-hint-changed-hook*
            *window-identifier-changed-hook*
            *window-fullscreen-requested-hook*
            *window-fullscreen-exit-requested-hook*
            *window-minimize-requested-hook*
            *container-created-hook*
            *container-focused-hook*
            *container-unfocused-hook*
            *container-split-hook*
            *container-destroy-hook*
            *container-resize-hook*
            *container-position-changed-hook*
            *workspace-switch-hook*
            *workspace-created-hook*
            *workspace-destroy-hook*
            *workspace-wallpaper-changed-hook*
            %output-created-hook
            %output-removed-hook
            %output-object-id-changed-hook
            %output-geometry-changed-hook
            %output-mode-changed-hook
            %output-done-hook
            %output-scale-changed-hook
            %output-name-changed-hook
            %output-description-changed-hook
            %output-position-changed-hook
            %output-dimensions-changed-hook
            *output-created-hook*
            *output-removed-hook*
            *output-object-id-changed-hook*
            *output-name-changed-hook*
            *output-wl-name-changed-hook*
            *output-description-changed-hook*
            *output-scale-changed-hook*
            *output-mode-changed-hook*
            *output-geometry-changed-hook*
            *output-done-hook*
            *output-position-changed-hook*
            *output-dimensions-changed-hook*
            *output-destroy-hook*
            *output-focus-hook*
            *output-wallpaper-changed-hook*
            *output-statusbar-changed-hook*
            %seat-created-hook
            %seat-removed-hook
            %seat-object-id-changed-hook
            %seat-window-pointer-entered-hook
            %seat-window-pointer-left-hook
            %seat-window-interacted-hook
            %seat-shell-interacted-hook
            %seat-op-delta-changed-hook
            %seat-op-released-hook
            %seat-pointer-position-changed-hook
            *seat-created-hook*
            *seat-destroy-hook*
            *seat-object-id-changed-hook*
            *seat-window-entered-changed-hook*
            *seat-window-interacted-hook*
            *seat-shell-interacted-hook*
            *seat-seat-op-delta-changed-hook*
            *seat-seat-op-released-hook*
            *seat-seat-pointer-position-changed-hook*
            *seat-window-focused-hook*
            *seat-focus-type-changed-hook*
            %keybinding-pressed-hook
            %keybinding-released-hook
            %keybinding-repeat-stopped-hook
            %keybinding-eaten-hook
            %keymap-cleared-hook
            *keymap-change-hook*
            *command-pre-hook*
            *command-post-hook*
            *startup-hook*
            *shutdown-hook*
            *restart-hook*
            *config-loaded-hook*
            *wallpaper-changed-hook*
            *keyboard-layout-changed-hook*
            %layer-shell-output-non-exclusive-area-changed-hook
            %layer-shell-seat-focus-changed-hook
            %xkb-config-destroyed-hook
            %xkb-config-keyboard-created-hook
            %xkb-config-keymap-succeeded-hook
            %xkb-config-keymap-failed-hook
            %xkb-config-keyboard-removed
            %xkb-keyboard-input-device-hook
            %xkb-keyboard-layout-changed-hook
            %xkb-keyboard-capslock-enabled-hook
            %xkb-keyboard-capslock-disabled-hook
            %xkb-keyboard-numlock-enabled-hook
            %xkb-keyboard-numlock-disabled-hook
            %input-manager-finished-hook
            %input-manager-device-created-hook
            %input-device-removed-hook
            %input-device-type-hook
            %input-device-name-hook
            %wlr-layer-surface-configure-hook
            %wlr-layer-surface-closed-hook
            %fractional-scale-preferred-scale-hook
            *surface-scale-changed-hook*
))

;;; hook record definition
;;  - NAME: unique symbol identifying the hook name
;;  - ARITY: number of arguments to be passed to the hook
;;  - FUNCTIONS: ordered list of (order . (symbol . module)) or (order . procedure)
(define-record-type <gliver-hook>
  (%make-gliver-hook name arity functions)
  gliver-hook?
  (name      gliver-hook-name)
  (arity     gliver-hook-arity)
  (functions gliver-hook-functions set-gliver-hook-functions!))

(define* (make-gliver-hook name #:optional (arity 0))
  "Create a new hook named NAME that expects ARITY arguments.
Parameters: (NAME [ARITY])
  - NAME: Symbol name for the hook.
  - ARITY: Integer number of arguments the hook expects (default 0).
Returns new <gliver-hook> record."
  (%make-gliver-hook name arity '()))

(define* (%gliver-hook-add! hook fn caller-module #:optional (order 999))
  "Add function or quoted symbol FN to HOOK with priority ORDER (default 999).
Parameters: (HOOK FN CALLER-MODULE [ORDER])
  - HOOK: <gliver-hook> record.
  - FN: Procedure or quoted symbol.
  - CALLER-MODULE: Module record of the caller.
  - ORDER: Integer priority (default 999, lower runs earlier)."
  (let* ((current-funcs (gliver-hook-functions hook))
         (fn-name (if (symbol? fn) fn (and (procedure? fn) (procedure-name fn))))
         (cleaned (filter (lambda (pair)
                            (let ((existing (cdr pair)))
                              (not (or
                                    (eq? existing fn)
                                    (and (symbol? fn) (pair? existing) (eq? (car existing) fn))
                                    (and fn-name
                                         (procedure? existing)
                                         (eq? (procedure-name existing) fn-name))))))
                          current-funcs))
         ;; for symbols, store it as a pair: (symbol . module)
         ;; for lambdas, just store the procedure.
         (item-to-store (if (symbol? fn)
                            (cons fn caller-module)
                            fn))
         (new-list (append cleaned (list (cons order item-to-store)))))
    (set-gliver-hook-functions! hook
                                (stable-sort new-list (lambda (a b) (< (car a) (car b)))))))

(define-syntax gliver-hook-add!
  (syntax-rules ()
    ;; match when the user provides an explicit order
    ((_ hook fn order)
     (%gliver-hook-add! hook fn (current-module) order))
    ;; match when the user omits the order (default is 999)
    ((_ hook fn)
     (%gliver-hook-add! hook fn (current-module)))))

(define (gliver-hook-remove! hook fn)
  "Remove function or quoted symbol FN from HOOK.
Parameters: (HOOK FN)
  - HOOK: <gliver-hook> record.
  - FN: Procedure or quoted symbol to remove."
  (let ((fn-name (if (symbol? fn) fn (and (procedure? fn) (procedure-name fn)))))
    (set-gliver-hook-functions! hook
                                (filter (lambda (pair)
                                          (let ((existing (cdr pair)))
                                            (not (or
                                                  (eq? existing fn)
                                                  (and (symbol? fn) (pair? existing) (eq? (car existing) fn))
                                                  (and fn-name
                                                       (procedure? existing)
                                                       (eq? (procedure-name existing) fn-name))))))
                                        (gliver-hook-functions hook)))))

(define (%gliver-hook-run hook strict? args)
  "Invoke all registered callbacks in HOOK with ARGS.
Parameters: (HOOK STRICT? ARGS)
  - HOOK: <gliver-hook> record.
  - STRICT?: Boolean, whether unhandled exceptions terminate the process.
  - ARGS: List of arguments passed to hook callbacks."
  (when *log-hooks*
    (log-debug "Running hook ~a ~a" (gliver-hook-name hook) args))
  (for-each
   (lambda (pair)
     (let ((item (cdr pair)))
       (catch #t
         (lambda ()
           (let ((fn (cond
                      ;; if it's a (symbol . module) pair, grab the latest definition
                      ((pair? item)
                       (catch #t
                         (lambda () (module-ref (cdr item) (car item)))
                         (lambda (k . r)
                           (log-error "Hook ~a: could not resolve ~a from ~a: ~a"
                                      (gliver-hook-name hook) (car item) (cdr item) r)
                           #f)))
                      ;; if it is a lambda, execute it directly
                      ((procedure? item)
                       item)
                      (else
                       (log-error "Invalid hook function format ~a" item)
                       #f))))
             (if (procedure? fn)
                 (apply fn args)
                 (log-error "Hook ~a: ~a is not a procedure"
                            (gliver-hook-name hook)
                            (if (pair? item) (car item) item)))))
         (lambda (key . rest)
           (log-error "Hook ~a: function raised ~a: ~a"
                      (gliver-hook-name hook) key rest)
           (when strict?
             (exit 1))))))
   (gliver-hook-functions hook)))

(define (gliver-hook-run! hook . args)
  "Run all functions in HOOK with ARGS in their defined order safely.
If a function fails, the error is logged and the rest of the callbacks continue.
Parameters: (HOOK . ARGS)
  - HOOK: <gliver-hook> record.
  - ARGS: List of arguments passed to hook callbacks."
  (%gliver-hook-run hook #f args))

(define (gliver-hook-run-strict! hook . args)
  "Run all functions in HOOK with ARGS in their defined order strictly.
If a function fails, the error is logged and Gliver is terminated.
Parameters: (HOOK . ARGS)
  - HOOK: <gliver-hook> record.
  - ARGS: List of arguments passed to hook callbacks."
  (%gliver-hook-run hook #t args))

(define (gliver-hook-clear! hook)
  "Remove all functions from HOOK.
Parameters: (HOOK)
  - HOOK: <gliver-hook> record to clear."
  (set-gliver-hook-functions! hook '()))

(define (gliver-hook-empty? hook)
  "Return #t if HOOK has no registered functions.
Parameters: (HOOK)
  - HOOK: <gliver-hook> record to check.
Returns #t if HOOK has no registered functions, #f otherwise."
  (null? (gliver-hook-functions hook)))

;;; river / wayland lifecycle hooks
(define-var *gliver-globals-bind-hook*
  (make-gliver-hook 'gliver-globals-bind 4)
  "Invoked during Wayland registry when a global interface is advertised.
Parameters: (REGISTRY PROTOCOL-NAME OBJECT-ID VERSION)
  - REGISTRY: Pointer to wl_registry.
  - PROTOCOL-NAME: String name of the advertised global interface.
  - OBJECT-ID: Integer Wayland object ID.
  - VERSION: Integer interface version.")

(define-var *gliver-globals-unbind-hook*
  (make-gliver-hook 'gliver-globals-unbind 0)
  "Invoked during compositor shutdown or unbinding of Wayland globals.
Parameters: None.")

(define-var *gliver-globals-verify-hook*
  (make-gliver-hook 'gliver-verify-unbind 0)
  "Invoked after initial roundtrip to verify that critical globals were bound successfully.
Parameters: None.")

(define-var *gliver-listeners-attach-hook*
  (make-gliver-hook 'gliver-listeners-attach 0)
  "Invoked after global binding to attach Wayland event listeners.
Parameters: None.")

(define-var *manager-connected-hook*
  (make-gliver-hook 'manager-connected 0)
  "Invoked when Gliver successfully connects to the Wayland display and syncs initial state.
Parameters: None.")

(define-var *manager-disconnected-hook*
  (make-gliver-hook 'manager-disconnected 0)
  "Invoked when the Gliver disconnects from the compositor.
Parameters: None.
NOTE: currently unused.")

(define-var *manager-destroy-hook*
  (make-gliver-hook 'manager-destroy 0)
  "Invoked when the window manager instance is destroyed.
Parameters: None.
NOTE: currently unused.")

(define-var *manager-manage-start-hook*
  (make-gliver-hook 'manager-manage-start 0)
  "Invoked when River compositor sends a manage_start event (starting manage_sequence).
Parameters: None.")

(define-var *manager-render-start-hook*
  (make-gliver-hook 'manager-render-start 0)
  "Invoked when River compositor sends a render_start event (starting render_sequence).
Parameters: None.")

(define-var *manager-tick-hook*
  (make-gliver-hook 'manager-tick 0)
  "Invoked on each iteration of the Wayland event loop dispatch.
Parameters: None.")

(define-var %manager-session-unlocked-hook
  (make-gliver-hook '%manager-session-unlocked 2)
  "Invoked when the River session is unlocked.
Parameters (DATA PROXY-MANAGER):
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_window_manager_v1 proxy.")

(define-var %manager-session-locked-hook
  (make-gliver-hook '%manager-session-locked 2)
  "Invoked when the River session is locked.
Parameters (DATA PROXY-MANAGER):
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_window_manager_v1 proxy.")

(define-var %window-created-hook
  (make-gliver-hook '%window-created 3)
  "Invoked when new window is created/advertised.
Parameters: (DATA PROXY-MANAGER PROXY-WIN)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_window_manager_v1 proxy.
  - PROXY-WIN: Pointer to advertised river_window_v1 proxy.")

(define-var *window-container-removed-hook*
  (make-gliver-hook 'window-container-removed 2)
  "Invoked when a window is removed from a container.
Parameters: (WINDOW CONTAINER)
  - WINDOW: <window> record being detached.
  - CONTAINER: <container> record (parent).")

(define-var *window-container-added-hook*
  (make-gliver-hook 'window-container-added 2)
  "Invoked when a window is placed into a container.
Parameters: (WINDOW CONTAINER)
  - WINDOW: <window> record being attached.
  - CONTAINER: <container> record target.")

(define-var %window-destroyed-hook
  (make-gliver-hook '%window-destroy 2)
  "Invoked just before river_window_v1 is destroyed from River's side.
Parameters: (DATA PROXY-WINDOW)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.")

(define-var %window-size-hint-changed-hook
  (make-gliver-hook '%window-size-hint-changed 5)
  "Invoked when a window updates its minimum and maximum sizing constraint hints.
NOTE: you probably want to use *window-size-hint-changed-hook* instead.
Parameters: (PROXY-WINDOW MIN-W MIN-H MAX-W MAX-H)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - MIN-W: Integer minimum preferred width in pixels.
  - MIN-H: Integer minimum preferred height in pixels.
  - MAX-W: Integer maximum preferred width in pixels.
  - MAX-H: Integer maximum preferred height in pixels.")

(define-var %window-size-changed-hook
  (make-gliver-hook '%window-size-changed 3)
  "Invoked when a window width and height dimensions are changed.
Parameters: (PROXY-WINDOW WIDTH HEIGHT)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - WIDTH: Integer surface width in pixels.
  - HEIGHT: Integer surface height in pixels.")

(define-var %window-app-id-changed-hook
  (make-gliver-hook '%window-app-id-changed 2)
  "Invoked when window app_id is changed.
Parameters: (PROXY-WINDOW APP-ID)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - APP-ID: String identifier of the application.")

(define-var %window-title-changed-hook
  (make-gliver-hook '%window-title-changed 2)
  "Invoked when window title string is changed.
Parameters: (PROXY-WINDOW TITLE)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - TITLE: String updated window title.")

(define-var %window-parent-changed-hook
  (make-gliver-hook '%window-parent-changed 2)
  "Invoked when window parent is changed.
Parameters: (PROXY-WINDOW PARENT-PROXY)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - PARENT-PROXY: Pointer to parent river_window_v1 proxy, or #f.")

(define-var %window-decoration-hint-changed-hook
  (make-gliver-hook '%window-decoration-hint-changed 2)
  "Invoked when client decoration mode hint is changed.
Parameters: (PROXY-WINDOW HINT)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - HINT: Integer decoration hint enum (CSD, SSD, No Preference).")

(define-var %window-pointer-move-requested-hook
  (make-gliver-hook '%window-pointer-move-requested 2)
  "Invoked when a client requests an interactive window move via seat pointer.
Parameters: (PROXY-WINDOW PROXY-SEAT)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.")

(define-var %window-pointer-resize-requested-hook
  (make-gliver-hook '%window-pointer-resize-requested 3)
  "Invoked when a client requests an interactive window resize via seat pointer.
Parameters: (PROXY-WINDOW PROXY-SEAT EDGES)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - EDGES: Integer bitmask of resizing edges.")

(define-var %window-menu-requested-hook
  (make-gliver-hook '%window-menu-requested 3)
  "Invoked when a client requests a window context menu at coordinates.
Parameters: (PROXY-WINDOW X Y)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - X: Integer horizontal surface coordinate in pixels.
  - Y: Integer vertical surface coordinate in pixels.")

(define-var %window-maximize-requested-hook
  (make-gliver-hook '%window-maximize-requested 1)
  "Invoked when a client requests to be maximized.
Parameters: (PROXY-WINDOW)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.")

(define-var %window-unmaximize-requested-hook
  (make-gliver-hook '%window-unmaximize-requested 1)
  "Invoked when a client requests to exit maximized state.
Parameters: (PROXY-WINDOW)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.")

(define-var %window-fullscreen-requested-hook
  (make-gliver-hook '%window-fullscreen-requested 2)
  "Invoked when a client requests fullscreen on a specified output.
Parameters: (PROXY-WINDOW PROXY-OUTPUT)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.")

(define-var %window-fullscreen-exit-requested-hook
  (make-gliver-hook '%window-fullscreen-exit-requested 1)
  "Invoked when a client requests to exit fullscreen state.
Parameters: (PROXY-WINDOW)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.")

(define-var %window-minimize-requested-hook
  (make-gliver-hook '%window-minimize-requested 1)
  "Invoked when a client requests to be minimized.
Parameters: (PROXY-WINDOW)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
Note: Completely unused in the codebase (high-level *window-minimize-requested-hook* is dispatched instead).")

(define-var %window-pid-changed-hook
  (make-gliver-hook '%window-pid-changed 2)
  "Invoked when client process PID is announced.
Parameters: (PROXY-WINDOW PID)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - PID: Integer process ID.")

(define-var %window-presentation-hint-changed-hook
  (make-gliver-hook '%window-presentation-hint-changed 2)
  "Invoked when a window presentation hint (async/vsync) is changed.
Parameters: (PROXY-WINDOW HINT)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - HINT: Integer presentation hint enum.")

(define-var %window-identifier-changed-hook
  (make-gliver-hook '%window-identifier-changed 2)
  "Invoked when a unique window identifier string is changed.
Parameters: (PROXY-WINDOW IDENTIFIER)
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.
  - IDENTIFIER: String unique identifier.")

(define-var *window-created-hook*
  (make-gliver-hook 'window-created 1)
  "Invoked when a new gliver <window> record is created.
Parameters: (WINDOW)
  - WINDOW: <window> record initialized.")

(define-var *window-container-moved-hook*
  (make-gliver-hook 'window-container-removed 3)
  "Invoked when a window moves from one container to another.
Parameters: (WINDOW TARGET-CONTAINER CURRENT-CONTAINER)
  - WINDOW: <window> record being moved.
  - TARGET-CONTAINER: <container> record destination.
  - CURRENT-CONTAINER: <container> record or #f; former container.")

(define-var *window-destroyed-hook*
  (make-gliver-hook 'window-destroyed 3)
  "Invoked when a window is closed and its resources are destroyed.
Parameters: (WINDOW CONTAINER WORKSPACE)
  - WINDOW: <window> record destroyed.
  - CONTAINER: <container> record or #f; container owning the window.
  - WORKSPACE: <workspace> record or #f; workspace owning the container.")

(define-var *window-focused-hook*
  (make-gliver-hook 'window-focused 1)
  "Invoked when a window gains keyboard focus.
Parameters: (WINDOW)
  - WINDOW: <window> record focused.")

(define-var *window-unfocused-hook*
  (make-gliver-hook 'window-unfocused 1)
  "Invoked when a window loses keyboard focus.
Parameters: (WINDOW)
  - WINDOW: <window> record unfocused.")

;;; NOTE: these are supposed to be helpful if stacking/floating
;;; layout is to be implemented/supported
(define-var *window-place-hook*
  (make-gliver-hook 'window-place 2)
  "Invoked when window stacking/layer ordering is modified.
Parameters: (WINDOW PLACE-MODE)
  - WINDOW: <window> record.
  - PLACE-MODE: Symbol placement mode.
Note: currently unused.")

(define-var *window-float-hook*
  (make-gliver-hook 'window-float 1)
  "Invoked when a window transitions to floating state.
Parameters: (WINDOW)
  - WINDOW: <window> record.
Note: currently unused.")

(define-var *window-unfloat-hook*
  (make-gliver-hook 'window-unfloat 1)
  "Invoked when a window transitions from floating to tiled state.
Parameters: (WINDOW)
  - WINDOW: <window> record.
NOTE: currently unused.")

(define-var *window-size-changed-hook*
  (make-gliver-hook 'window-size-changed 3)
  "Invoked when high-level window dimensions change.
Parameters: (WINDOW WIDTH HEIGHT)
  - WINDOW: <window> record.
  - WIDTH: Integer surface width in pixels.
  - HEIGHT: Integer surface height in pixels.")

(define-var *window-size-hint-changed-hook*
  (make-gliver-hook 'window-size-hint-changed 5)
  "Invoked when high-level window sizing constraints change.
Parameters: (WINDOW MIN-W MIN-H MAX-W MAX-H)
  - WINDOW: <window> record.
  - MIN-W: Integer minimum preferred width in pixels.
  - MIN-H: Integer minimum preferred height in pixels.
  - MAX-W: Integer maximum preferred width in pixels.
  - MAX-H: Integer maximum preferred height in pixels.")

(define-var *window-app-id-changed-hook*
  (make-gliver-hook 'window-app-id-changed 2)
  "Invoked when a window application ID updates.
Parameters: (WINDOW APP-ID)
  - WINDOW: <window> record.
  - APP-ID: String application identifier.")

(define-var *window-title-changed-hook*
  (make-gliver-hook 'window-title-changed 2)
  "Invoked when a window title string updates.
Parameters: (WINDOW TITLE)
  - WINDOW: <window> record.
  - TITLE: String updated window title.")

(define-var *window-decoration-hint-changed-hook*
  (make-gliver-hook 'window-decoration-hint-changed 2)
  "Invoked when window decoration mode hint changes.
Parameters: (WINDOW HINT)
  - WINDOW: <window> record.
  - HINT: Integer decoration mode hint enum.")

(define-var *window-pointer-move-requested-hook*
  (make-gliver-hook 'window-pointer-move-requested 2)
  "Invoked when a window interactive move is initiated.
Parameters: (WINDOW SEAT)
  - WINDOW: <window> record.
  - SEAT: <seat> record.
NOTE: currently unused.")

(define-var *window-pointer-resize-requested-hook*
  (make-gliver-hook 'window-pointer-resize-requested 3)
  "Invoked when a window interactive resize is initiated.
Parameters: (WINDOW SEAT EDGES)
  - WINDOW: <window> record.
  - SEAT: <seat> record.
  - EDGES: Integer bitmask of resizing edges.
NOTE: currently unused.")

(define-var *window-menu-requested-hook*
  (make-gliver-hook 'window-menu-requested 3)
  "Invoked when a window menu is requested.
Parameters: (WINDOW SEAT X Y)
  - WINDOW: <window> record.
  - SEAT: <seat> record.
  - X: Integer horizontal surface coordinate in pixels.
  - Y: Integer vertical surface coordinate in pixels.
NOTE: currently unused.")

(define-var *window-resize-start-hook*
  (make-gliver-hook 'window-resize-start 1)
  "Invoked when an interactive window resize begins.
Parameters: (WINDOW)
  - WINDOW: <window> record being resized.")

(define-var *window-resize-end-hook*
  (make-gliver-hook 'window-resize-end 1)
  "Invoked when an interactive window resize completes.
Parameters: (WINDOW)
  - WINDOW: <window> record resized.")

(define-var *window-capabilities-changed-hook*
  (make-gliver-hook 'window-capabilities-changed 2)
  "Invoked when window capabilities (e.g. can-maximize, can-fullscreen) are changed.
Parameters: (WINDOW CAPABILITIES)
  - WINDOW: <window> record.
  - CAPABILITIES: Integer capabilities flag bitmask (e.g. RIVER_WINDOW_V1_CAPABILITIES_WINDOW_MENU).")

(define-var *window-fullscreen-entered-hook*
  (make-gliver-hook 'window-fullscreen-entered 2)
  "Invoked when a window enters fullscreen mode.
Parameters: (WINDOW PREV-STATUS)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous fullscreen status.")

(define-var *window-fullscreen-exited-hook*
  (make-gliver-hook 'window-fullscreen-exited 2)
  "Invoked when a window exits fullscreen mode.
Parameters: (WINDOW PREV-STATUS)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous fullscreen status.")

(define-var *window-fullscreen-entered-informed-hook*
  (make-gliver-hook 'window-fullscreen-entered-informed 2)
  "Invoked when a window is informed that it entered fullscreen.
Parameters: (WINDOW OUTPUT)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous fullscreen status.")

(define-var *window-fullscreen-exited-informed-hook*
  (make-gliver-hook 'window-fullscreen-exited-informed 2)
  "Invoked when a window is informed that it exited fullscreen.
Parameters: (WINDOW OUTPUT)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous fullscreen status.")

(define-var *window-maximized-hook*
  (make-gliver-hook 'window-maximized 2)
  "Invoked when a window enters maximized state.
Parameters: (WINDOW PREV-STATUS)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous maximized status.")

(define-var *window-unmaximized-hook*
  (make-gliver-hook 'window-unmaximized 2)
  "Invoked when a window exits maximized state.
Parameters: (WINDOW PREV-STATUS)
  - WINDOW: <window> record.
  - PREV-STATUS: Boolean previous maximized status.")

(define-var *window-pid-changed-hook*
  (make-gliver-hook 'window-pid-changed 2)
  "Invoked when window process ID is changed.
Parameters: (WINDOW PID)
  - WINDOW: <window> record.
  - PID: Integer process identifier.")

(define-var *window-parent-changed-hook*
  (make-gliver-hook 'window-parent-changed 2)
  "Invoked when window parent is changed.
Parameters: (WINDOW PARENT)
  - WINDOW: <window> record.
  - PARENT: Pointer to parent river_window_v1 proxy, or #f.")

(define-var *window-presentation-hint-changed-hook*
  (make-gliver-hook 'window-presentation-hint-changed 2)
  "Invoked when window presentation hint is changed.
Parameters: (WINDOW HINT)
  - WINDOW: <window> record.
  - HINT: Integer presentation mode flag (e.g. RIVER_OUTPUT_V1_PRESENTATION_MODE_VSYNC).")

(define-var *window-identifier-changed-hook*
  (make-gliver-hook 'window-identifier-changed 2)
  "Invoked when window presentation hint is changed.
Parameters: (WINDOW IDENTIFIER)
  - WINDOW: <window> record.
  - IDENTIFIER: String unique window identifier.")

(define-var *window-fullscreen-requested-hook*
  (make-gliver-hook 'window-fullscreen-requested 1)
  "Invoked when a client requests to enter fullscreen mode.
Parameters: (WINDOW)
  - WINDOW: <window> record.")

(define-var *window-fullscreen-exit-requested-hook*
  (make-gliver-hook 'window-fullscreen-exit-requested 1)
  "Invoked when a client requests to exit fullscreen mode.
Parameters: (WINDOW)
  - WINDOW: <window> record.")

(define-var *window-minimize-requested-hook*
  (make-gliver-hook 'window-minimize-requested 1)
  "Invoked when a client requests to be minimized.
Parameters: (WINDOW)
  - WINDOW: <window> record.")

(define-var *container-created-hook*
  (make-gliver-hook 'container-created 1)
  "Invoked when a new <container> record is created.
Parameters: (CONTAINER)
  - CONTAINER: <container> record newly created.")

(define-var *container-focused-hook*
  (make-gliver-hook 'container-focused 1)
  "Invoked when a container is focused.
Parameters: (CONTAINER)
  - CONTAINER: <container> record focused.")

(define-var *container-unfocused-hook*
  (make-gliver-hook 'container-unfocused 1)
  "Invoked when a container is unfocused.
Parameters: (CONTAINER)
  - CONTAINER: <container> record unfocused.")

(define-var *container-split-hook*
  (make-gliver-hook 'container-split 2)
  "Invoked when a container is split into two slots.
Parameters: (CONTAINER NEW-CONTAINER)
  - CONTAINER: <container> record that was split.
  - NEW-CONTAINER: <container> record newly created.")

(define-var *container-destroy-hook*
  (make-gliver-hook 'container-destroy 2)
  "Invoked when a container is destroyed and removed from its workspace.
Parameters: (CONTAINER WORKSPACE)
  - CONTAINER: <container> record destroyed.
  - WORKSPACE: <workspace> record owning the container.")

(define-var *container-resize-hook*
  (make-gliver-hook 'container-resize 1)
  "Invoked when a container dimensions/size change.
Parameters: (CONTAINER)
  - CONTAINER: <container> record resized.")

(define-var *container-position-changed-hook*
  (make-gliver-hook 'container-resize 1)
  "Invoked when a container position change.
Parameters: (CONTAINER)
  - CONTAINER: <container> record resized.")

(define-var *workspace-switch-hook*
  (make-gliver-hook 'workspace-switch 2)
  "Invoked when the active workspace on an output is changed.
Parameters: (WORKSPACE PREV-WORKSPACE)
  - WORKSPACE: <workspace> record newly active.
  - PREV-WORKSPACE: <workspace> record or #f; previously active workspace.")

(define-var *workspace-created-hook*
  (make-gliver-hook 'workspace-created 1)
  "Invoked when a new <workspace> record is created.
Parameters: (WORKSPACE)
  - WORKSPACE: <workspace> record newly created.")

(define-var *workspace-destroy-hook*
  (make-gliver-hook 'workspace-destroy 1)
  "Invoked when a workspace is removed.
Parameters: (WORKSPACE)
  - WORKSPACE: <workspace> record removed.")

(define-var *workspace-wallpaper-changed-hook*
  (make-gliver-hook 'workspace-wallpaper-changed 2)
  "Invoked when a workspace wallpaper is changed.
Parameters: (WORKSPACE WALLPAPER)
  - WORKSPACE: <workspace> record.
  - WALLPAPER: String path, color string, or symbol mode.")

(define-var %output-created-hook
  (make-gliver-hook '%output-created 3)
  "Invoked when a new output is advertised.
Parameters: (DATA PROXY-MANAGER PROXY-OUTPUT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_window_manager_v1 proxy.
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.")

(define-var %output-removed-hook
  (make-gliver-hook '%output-destroy 2)
  "Invoked when an output has been disconnected.
Parameters: (DATA PROXY-OUTPUT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.")

(define-var %output-object-id-changed-hook
  (make-gliver-hook '%output-object-id-changed 3)
  "Invoked when an output Wayland object ID changes.
Parameters: (DATA PROXY-OUTPUT OBJECT-ID)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.
  - OBJECT-ID: Integer object IDs.")

(define-var %output-geometry-changed-hook
  (make-gliver-hook '%output-geometry-changed 10)
  "Invoked when wl_output geometric properties are advertised.
Parameters: (DATA PROXY X Y PHYSICAL-WIDTH PHYSICAL-HEIGHT SUBPIXEL MAKE MODEL TRANSFORM)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.
  - X: Integer horizontal coordinate in compositor logical space.
  - Y: Integer vertical coordinate in compositor logical space.
  - PHYSICAL-WIDTH: Integer physical screen width in millimeters.
  - PHYSICAL-HEIGHT: Integer physical screen height in millimeters.
  - SUBPIXEL: Integer subpixel orientation code.
  - MAKE: String or #f; manufacturer name.
  - MODEL: String or #f; model name.
  - TRANSFORM: Integer buffer transform code.")

(define-var %output-mode-changed-hook
  (make-gliver-hook '%output-mode-changed 6)
  "Invoked when wl_output mode is advertised.
Parameters: (DATA PROXY FLAGS WIDTH HEIGHT REFRESH)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.
  - FLAGS: Integer mode flags bitfield (1 = current, 2 = preferred).
  - WIDTH: Integer mode width in pixels.
  - HEIGHT: Integer mode height in pixels.
  - REFRESH: Integer vertical refresh rate in mHz.")

(define-var %output-done-hook
  (make-gliver-hook '%output-done 2)
  "Invoked when all wl_output properties in the current batch have been sent.
Parameters: (DATA PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.")

(define-var %output-scale-changed-hook
  (make-gliver-hook '%output-scale-changed 3)
  "Invoked when wl_output scaling factor changes.
Parameters: (DATA PROXY FACTOR)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.
  - FACTOR: Integer scaling factor.")

(define-var %output-name-changed-hook
  (make-gliver-hook '%output-name-changed 3)
  "Invoked when wl_output advertises hardware output name.
Parameters: (DATA PROXY NAME)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.
  - NAME: String hardware output name (e.g. \"eDP-1\").")

(define-var %output-description-changed-hook
  (make-gliver-hook '%output-description-changed 3)
  "Invoked when wl_output advertises human-readable description.
Parameters: (DATA PROXY DESCRIPTION)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to wl_output proxy.
  - DESCRIPTION: String human-readable description.")

(define-var %output-position-changed-hook
  (make-gliver-hook '%output-position-changed 4)
  "Invoked when output global screen coordinates are changed.
Parameters: (DATA PROXY-OUTPUT X Y)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.
  - X: Integer global horizontal coordinate in pixels.
  - Y: Integer global vertical coordinate in pixels.")

(define-var %output-dimensions-changed-hook
  (make-gliver-hook '%output-dimensions-changed 4)
  "Invoked when output width and height dimensions are changed.
Parameters: (DATA PROXY-OUTPUT WIDTH HEIGHT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-OUTPUT: Pointer to river_output_v1 proxy.
  - WIDTH: Integer output width in pixels.
  - HEIGHT: Integer output height in pixels.")

(define-var *output-created-hook*
  (make-gliver-hook 'output-created 1)
  "Invoked when an <output> record is created.
Parameters: (OUTPUT)
  - OUTPUT: <output> record initialized.")

(define-var *output-removed-hook*
  (make-gliver-hook 'output-removed 1)
  "Invoked when an output is removed.
Parameters: (OUTPUT)
  - OUTPUT: <output> record removed.")

(define-var *output-object-id-changed-hook*
  (make-gliver-hook 'output-object-id-changed 2)
  "Invoked when an output Wayland proxy object ID is changed.
Parameters: (OUTPUT PREV-OBJECT-ID)
  - OUTPUT: <output> record.
  - PREV-OBJECT-ID: Integer or #f; previous object ID.")

(define-var *output-name-changed-hook*
  (make-gliver-hook 'output-name-changed 3)
  "Invoked when an output name changes.
Parameters: (OUTPUT OLD-NAME NEW-NAME)
  - OUTPUT: <output> record.
  - OLD-NAME: String previous output name.
  - NEW-NAME: String new output name.")

(define-var *output-wl-name-changed-hook*
  (make-gliver-hook 'output-wl-name-changed 2)
  "Invoked when an output's wl_output hardware name is changed.
Parameters: (OUTPUT NAME)
  - OUTPUT: <output> record.
  - NAME: String hardware name (e.g. \"eDP-1\", \"HDMI-A-1\").")

(define-var *output-description-changed-hook*
  (make-gliver-hook 'output-description-changed 2)
  "Invoked when an output's wl_output description is changed.
Parameters: (OUTPUT DESCRIPTION)
  - OUTPUT: <output> record.
  - DESCRIPTION: String human-readable description.")

(define-var *output-scale-changed-hook*
  (make-gliver-hook 'output-scale-changed 2)
  "Invoked when an output's wl_output scaling factor changes.
Parameters: (OUTPUT FACTOR)
  - OUTPUT: <output> record.
  - FACTOR: Integer scaling factor.")

(define-var *output-mode-changed-hook*
  (make-gliver-hook 'output-mode-changed 5)
  "Invoked when an output's mode is changed.
Parameters: (OUTPUT FLAGS WIDTH HEIGHT REFRESH)
  - OUTPUT: <output> record.
  - FLAGS: Integer mode flags bitfield.
  - WIDTH: Integer mode width in pixels.
  - HEIGHT: Integer mode height in pixels.
  - REFRESH: Integer vertical refresh rate in mHz.")

(define-var *output-geometry-changed-hook*
  (make-gliver-hook 'output-geometry-changed 7)
  "Invoked when wl_output geometric properties are advertised.
Parameters: (OUTPUT PHYSICAL-WIDTH PHYSICAL-HEIGHT SUBPIXEL MAKE MODEL TRANSFORM)
  - OUTPUT: <output> record.
  - PHYSICAL-WIDTH: Integer physical screen width in millimeters.
  - PHYSICAL-HEIGHT: Integer physical screen height in millimeters.
  - SUBPIXEL: Symbol subpixel orientation (e.g. 'unknown, 'horizontal-rgb).
  - MAKE: String or #f; manufacturer name.
  - MODEL: String or #f; model name.
  - TRANSFORM: Symbol buffer transform (e.g. 'normal, '90).")

(define-var *output-done-hook*
  (make-gliver-hook 'output-done 1)
  "Invoked when all wl_output properties for an output in the current batch have completed.
Parameters: (OUTPUT)
  - OUTPUT: <output> record.")

(define-var *output-position-changed-hook*
  (make-gliver-hook 'output-position-changed 3)
  "Invoked when an output position coordinates are changed.
Parameters: (OUTPUT X Y)
  - OUTPUT: <output> record.
  - X: Integer output horizontal coordinate in pixels.
  - Y: Integer output vertical coordinate in pixels.")

(define-var *output-dimensions-changed-hook*
  (make-gliver-hook 'output-dimensions-changed 3)
  "Invoked when an output dimensions are changed.
Parameters: (OUTPUT WIDTH HEIGHT)
  - OUTPUT: <output> record.
  - WIDTH: Integer output width in pixels.
  - HEIGHT: Integer output height in pixels.")

(define-var *output-destroy-hook*
  (make-gliver-hook 'output-destroy 1)
  "Invoked when an output is destroyed.
Parameters: (OUTPUT)
  - OUTPUT: <output> record destroyed.")

(define-var *output-focus-hook*
  (make-gliver-hook 'output-focus 2)
  "Invoked when focus transitions between outputs.
Parameters: (OUTPUT PREV-OUTPUT)
  - OUTPUT: <output> record newly focused.
  - PREV-OUTPUT: <output> record or #f; previously focused output.")

(define-var *output-wallpaper-changed-hook*
  (make-gliver-hook 'output-wallpaper-changed 2)
  "Invoked when output's wallpaper is changed.
Parameters: (OUTPUT WALLPAPER)
  - OUTPUT: <output> record.
  - WALLPAPER: String path, color string, or symbol.")

(define-var *output-statusbar-changed-hook*
  (make-gliver-hook 'output-statusbar-changed 2)
  "Invoked when a statusbar is attached or modified on an output.
Parameters: (OUTPUT STATUSBAR)
  - OUTPUT: <output> record.
  - STATUSBAR: <statusbar> record instance.")

(define-var %seat-created-hook
  (make-gliver-hook '%seat-created 3)
  "Invoked when a seat is advertised.
Attach the river_seat_v1 listener.
Parameters: (DATA MANAGER SEAT-PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - MANAGER: Pointer to river_window_manager_v1 proxy.
  - SEAT-PROXY: Pointer to river_seat_v1 proxy.")

(define-var %seat-removed-hook
  (make-gliver-hook '%seat-removed 2)
  "Invoked when a seat is removed from compositor.
Parameters: (DATA PROXY-SEAT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.")

(define-var %seat-object-id-changed-hook
  (make-gliver-hook '%seat-object-id-changed 3)
  "Invoked when a wl_seat is advertised river_seat_v1.
Parameters: (DATA PROXY-SEAT OBJECT-ID)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - OBJECT-ID: Integer Wayland object ID of the wl_seat global.")

(define-var %seat-window-pointer-entered-hook
  (make-gliver-hook '%seat-window-pointer-entered 3)
  "Invoked when a seat pointer enters a window area.
Parameters: (DATA PROXY-SEAT PROXY-WINDOW)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - PROXY-WINDOW: Pointer to river_window_v1 proxy.")

(define-var %seat-window-pointer-left-hook
  (make-gliver-hook '%seat-window-pointer-left 2)
  "Invoked when a seat pointer leaves a window area.
Parameters: (DATA PROXY-SEAT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.")

(define-var %seat-window-interacted-hook
  (make-gliver-hook '%seat-window-interacted 3)
  "Invoked when a seat interacts (click or input) with a window surface.
Parameters: (DATA PROXY-SEAT PROXY-WIN)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - PROXY-WIN: Pointer to river_window_v1 proxy.")

(define-var %seat-shell-interacted-hook
  (make-gliver-hook '%seat-shell-interacted 3)
  "Invoked when a seat interacts (click or input) with a shell surface.
Parameters: (DATA PROXY-SEAT SHELL-PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - SHELL-PROXY: Pointer to river_shell_surface_v1 proxy.")

(define-var %seat-op-delta-changed-hook
  (make-gliver-hook '%seat-op-delta-changed 4)
  "Invoked when a pointer/touch position delta changes during an interactive operation.
Parameters: (DATA PROXY-SEAT DX DY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - DX: Integer horizontal delta since operation start.
  - DY: Integer vertical delta since operation start.")

(define-var %seat-op-released-hook
  (make-gliver-hook '%seat-op-released 2)
  "Invoked when a seat interaction is released (pointer/touch release).
Parameters: (DATA PROXY-SEAT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.")

(define-var %seat-pointer-position-changed-hook
  (make-gliver-hook '%seat-pointer-position-changed 4)
  "Invoked when a pointer position update in compositor logical coordinates.
Parameters: (DATA PROXY-SEAT X Y)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-SEAT: Pointer to river_seat_v1 proxy.
  - X: Integer logical horizontal pointer position.
  - Y: Integer logical vertical pointer position.")

(define-var *seat-created-hook*
  (make-gliver-hook 'seat-created 1)
  "Invoked when a <seat> record is created.
Parameters: (SEAT)
  - SEAT: <seat> record.")

(define-var *seat-destroy-hook*
  (make-gliver-hook 'seat-destroy 1)
  "Invoked when a <seat> record is destroyed.
Parameters: (SEAT)
  - SEAT: <seat> record destroyed.")

(define-var *seat-object-id-changed-hook*
  (make-gliver-hook 'seat-object-id-changed 2)
  "Invoked when a <seat> record wl_seat is updated.
Parameters: (SEAT PREV-OBJECT-ID)
  - SEAT: <seat> record.
  - PREV-OBJECT-ID: Integer or #f; previous object ID.")

(define-var *seat-window-entered-changed-hook*
  (make-gliver-hook 'seat-window-entered-changed 2)
  "Invoked when a <seat> enters a window.
Parameters: (SEAT WINDOW)
  - SEAT: <seat> record.
  - WINDOW: <window> record or #f; window entered.")

(define-var *seat-window-interacted-hook*
  (make-gliver-hook 'seat-window-interacted 2)
  "Invoked when a <seat> interacts with a window surface.
Parameters: (SEAT WINDOW)
  - SEAT: <seat> record.
  - WINDOW: <window> record interacted with.")

(define-var *seat-shell-interacted-hook*
  (make-gliver-hook 'seat-shell-interacted 2)
  "Invoked when a <seat> interacts with a shell surface.
Parameters: (SEAT PROXY-SHELL)
  - SEAT: <seat> record.
  - PROXY-SHELL: Pointer to river_shell_surface_v1 proxy.")

(define-var *seat-seat-op-delta-changed-hook*
  (make-gliver-hook 'seat-seat-op-delta-changed 3)
  "Invoked when a <seat> position update in compositor logical coordinates.
Parameters: (SEAT DX DY)
  - SEAT: <seat> record.
  - DX: Integer horizontal pointer delta.
  - DY: Integer vertical pointer delta.")

(define-var *seat-seat-op-released-hook*
  (make-gliver-hook 'seat-seat-op-released 1)
  "Invoked when a <seat> interaction is released (pointer/touch release).
Parameters: (SEAT)
  - SEAT: <seat> record.")

(define-var *seat-seat-pointer-position-changed-hook*
  (make-gliver-hook 'seat-seat-pointer-position-changed 3)
  "Invoked when a <seat> position update in compositor logical coordinates.
Parameters: (SEAT X Y)
  - SEAT: <seat> record.
  - X: Integer logical horizontal pointer position.
  - Y: Integer logical vertical pointer position.")

(define-var *seat-window-focused-hook*
  (make-gliver-hook 'seat-window-focused 2)
  "Invoked when a <seat> focuses a window.
Parameters: (SEAT WINDOW)
  - SEAT: <seat> record.
  - WINDOW: <window> record or #f; focused window.")

(define-var *seat-focus-type-changed-hook*
  (make-gliver-hook 'seat-window-focused 2)
  "Invoked when a <seat> changes its focus type.
Parameters: (SEAT TYPE)
  - SEAT: <seat> record.
  - TYPE: Symbol previous focus type ('exclusive, 'non-exclusive, or 'none).")

(define-var %keybinding-pressed-hook
  (make-gliver-hook '%keybinding-pressed-hook 1)
  "Invoked when key binding is pressed.
Parameters: (PROXY-BINDING)
  - PROXY-BINDING: Pointer to river_xkb_binding_v1 proxy.")

(define-var %keybinding-released-hook
  (make-gliver-hook '%keybinding-released-hook 1)
  "Invoked when key binding is released.
Parameters: (PROXY-BINDING)
  - PROXY-BINDING: Pointer to river_xkb_binding_v1 proxy.")

(define-var %keybinding-repeat-stopped-hook
  (make-gliver-hook '%keybinding-repeat-stopped-hook 1)
  "Invoked when key binding repeat is stopped.
Parameters: (PROXY-BINDING)
  - PROXY-BINDING: Pointer to river_xkb_binding_v1 proxy.")

(define-var %keybinding-eaten-hook
  (make-gliver-hook '%keybinding-eaten-hook 1)
  "Invoked when a binding is eaten on seat.
Parameters: (PROXY-SEAT)
  - PROXY-SEAT: Pointer to river_xkb_bindings_seat_v1 proxy.")

(define-var %keymap-cleared-hook
  (make-gliver-hook '%keymap-cleared-hook 1)
  "Invoked when bindings in a keymap are cleared.
Parameters: (KEYMAP)
  - KEYMAP: <keymap> record that was cleared.")

(define-var *keymap-change-hook*
  (make-gliver-hook 'keymap-change 1)
  "Invoked when active keymap changes.
Parameters: (TARGET-MODE)
  - TARGET-MODE: <keymap> record or symbol representing the target keymap mode.")

(define-var *command-pre-hook*
  (make-gliver-hook 'command-pre 2)
  "Invoked before an interactive command is executed via command-run.
Parameters: (COMMAND-NAME ARGS RESULT)
  - COMMAND-NAME: Symbol representing the command name.
  - ARGS: List of arguments passed to the command.
  - RESULT: Value returned by the command, or #f on failure.")

(define-var *command-post-hook*
  (make-gliver-hook 'command-post 3)
  "Invoked after an interactive command is executed via command-run.
Parameters: (COMMAND-NAME ARGS RESULT)
  - COMMAND-NAME: Symbol representing the command name.
  - ARGS: List of arguments passed to the command.
  - RESULT: Value returned by the command, or #f on failure.")

(define-var *startup-hook*
  (make-gliver-hook 'startup 0)
  "Invoked when Gliver startup sequence completes.
Parameters: None.")

(define-var *shutdown-hook*
  (make-gliver-hook 'shutdown 0)
  "Invoked when Gliver begins its shutdown sequence.
Parameters: None.")

(define-var *restart-hook*
  (make-gliver-hook 'restart 0)
  "Invoked when Gliver initiates a process restart.
Parameters: None.")

(define-var *config-loaded-hook*
  (make-gliver-hook 'config-loaded 0)
  "Invoked after user configuration (init.scm) has been loaded or reloaded.
Parameters: None.")

(define-var *wallpaper-changed-hook*
  (make-gliver-hook 'wallpaper-changed 1)
  "Invoked when global wallpaper setting is updated.
Parameters: (PATH-OR-COLOR)
  - PATH-OR-COLOR: String file path or color string.")

(define-var *keyboard-layout-changed-hook*
  (make-gliver-hook 'keyboard-layout-changed 2)
  "Invoked when keyboard layout changes.
Parameters: (LAYOUT-INDEX LAYOUT-CODE)
  - LAYOUT-INDEX: Integer layout index (0-indexed).
  - LAYOUT-CODE: String short layout code (e.g. \"us\", \"ara\").")

(define-var %layer-shell-output-non-exclusive-area-changed-hook
  (make-gliver-hook '%layer-shell-output-non-exclusive-area-changed-hook 6)
  "Invoked when non exclusive area of a layer shell output changes.
Window manager should respect this area and update output available space accordingly.
The area maybe occupied by layer shell components like statusbar.
Parameters: (DATA PROXY-LS-OUTPUT X Y WIDTH HEIGHT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LS-OUTPUT: Pointer to river_layer_shell_output_v1 proxy.
  - X: Integer remaining usable area top-left corner global x coordinate.
  - Y: Integer remaining usable area top-left corner global y coordinate.
  - WIDTH: Integer remaining usable area width of the output.
  - HEIGHT: Integer remaining usable area height of the output.")

(define-var %layer-shell-seat-focus-changed-hook
  (make-gliver-hook '%layer-shell-seat-focus-changed-hook 3)
  "Invoked when seat focus changes between exclusive and non-exclusive areas.
Parameters: (DATA PROXY-LS-SEAT TYPE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LS-SEAT: Pointer to river_layer_shell_seat_v1 proxy.
  - TYPE: Symbol previous focus type ('exclusive, 'non-exclusive, or 'none).")

(define-var %xkb-config-destroyed-hook
  (make-gliver-hook '%xkb-config-destroyed-hook 2)
  "Invoked when river decides to stop sending events for river_xkb_config_v1 object.
It will be invoked after sending the stop request and it means that the object should be destroyed.
Parameters: (DATA PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to river_xkb_config_v1 proxy.")

(define-var %xkb-config-keyboard-created-hook
  (make-gliver-hook '%xkb-config-keyboard-created-hook 3)
  "Invoked when a new river_xkb_keyboard_v1 is advertised by compositor.
Parameters: (DATA PROXY-CONFIG PROXY-KEYBOARD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-CONFIG: Pointer to river_xkb_config_v1 proxy.
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %xkb-config-keymap-succeeded-hook
  (make-gliver-hook '%xkb-config-keymap-succeeded-hook 2)
  "Invoked when created river_xkb_keymap_v1 via river_xkb_config_v1 succeeded.
It's possible after the event to set this keymap to a keyboard.
Parameters: (DATA PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to river_xkb_keymap_v1 proxy.")

(define-var %xkb-config-keymap-failed-hook
  (make-gliver-hook '%xkb-config-keymap-failed-hook 3)
  "Invoked when created river_xkb_keymap_v1 via river_xkb_config_v1 failed.
This may be error in configuration like incorrect language.
Parameters: (DATA PROXY ERROR-MSG)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to river_xkb_keymap_v1 proxy.
  - ERROR-MSG: String of the error message.")

(define-var %xkb-config-keyboard-removed
  (make-gliver-hook '%xkb-config-keyboard-removed 2)
  "Invoked when river_xkb_keyboard_v1 is removed from compositor.
Parameters: (DATA PROXY)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %xkb-keyboard-input-device-hook
  (make-gliver-hook '%xkb-keyboard-input-device-hook 3)
  "Invoked when river_xkb_keyboard_v1 is associated with river_input_device_v1.
Parameters: (DATA PROXY-KEYBOARD PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.")

(define-var %xkb-keyboard-layout-changed-hook
  (make-gliver-hook '%xkb-keyboard-layout-changed-hook 4)
  "Invoked when active layout on river_xkb_keyboard_v1 changes.
Parameters: (DATA PROXY-KEYBOARD INDEX NAME)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.
  - INDEX: Integer 0-based layout index.
  - NAME: String layout name or #f.")

(define-var %xkb-keyboard-capslock-enabled-hook
  (make-gliver-hook '%xkb-keyboard-capslock-enabled-hook 2)
  "Invoked when capslock is enabled on river_xkb_keyboard_v1.
Parameters: (DATA PROXY-KEYBOARD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %xkb-keyboard-capslock-disabled-hook
  (make-gliver-hook '%xkb-keyboard-capslock-disabled-hook 2)
  "Invoked when capslock is disabled on river_xkb_keyboard_v1.
Parameters: (DATA PROXY-KEYBOARD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %xkb-keyboard-numlock-enabled-hook
  (make-gliver-hook '%xkb-keyboard-numlock-enabled-hook 2)
  "Invoked when numlock is enabled on river_xkb_keyboard_v1.
Parameters: (DATA PROXY-KEYBOARD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %xkb-keyboard-numlock-disabled-hook
  (make-gliver-hook '%xkb-keyboard-numlock-disabled-hook 2)
  "Invoked when numlock is disabled on river_xkb_keyboard_v1.
Parameters: (DATA PROXY-KEYBOARD)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-KEYBOARD: Pointer to river_xkb_keyboard_v1 proxy.")

(define-var %input-manager-finished-hook
  (make-gliver-hook '%input-manager-finished-hook 2)
  "Invoked when river compositor has finished sending events for river_input_manager_v1.
Parameters: (DATA PROXY-MANAGER)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_input_manager_v1 proxy.")

(define-var %input-manager-device-created-hook
  (make-gliver-hook '%input-manager-device-created-hook 3)
  "Invoked when a new river_input_device_v1 is advertised.
Parameters: (DATA PROXY-MANAGER PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-MANAGER: Pointer to river_input_manager_v1 proxy.
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.")

(define-var %input-device-removed-hook
  (make-gliver-hook '%input-device-removed-hook 2)
  "Invoked when river_input_device_v1 is removed from compositor.
Parameters: (DATA PROXY-DEVICE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.")

(define-var %input-device-type-hook
  (make-gliver-hook '%input-device-type-hook 3)
  "Invoked when river_input_device_v1 type is advertised.
Parameters: (DATA PROXY-DEVICE TYPE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.
  - TYPE: Integer type enum (0=keyboard, 1=pointer, 2=touch, 3=tablet).")

(define-var %input-device-name-hook
  (make-gliver-hook '%input-device-name-hook 3)
  "Invoked when river_input_device_v1 name is advertised.
Parameters: (DATA PROXY-DEVICE NAME)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-DEVICE: Pointer to river_input_device_v1 proxy.
  - NAME: String device name.")

(define-var %wlr-layer-surface-configure-hook
  (make-gliver-hook '%wlr-layer-surface-configure-hook 5)
  "Invoked when zwlr_layer_surface_v1 is configured by compositor.
Parameters: (DATA PROXY-LAYER-SURFACE SERIAL WIDTH HEIGHT)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LAYER-SURFACE: Pointer to zwlr_layer_surface_v1 proxy.
  - SERIAL: Integer serial number from compositor.
  - WIDTH: Integer allocated width in pixels.
  - HEIGHT: Integer allocated height in pixels.")

(define-var %wlr-layer-surface-closed-hook
  (make-gliver-hook '%wlr-layer-surface-closed-hook 2)
  "Invoked when zwlr_layer_surface_v1 is closed by compositor.
Parameters: (DATA PROXY-LAYER-SURFACE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-LAYER-SURFACE: Pointer to zwlr_layer_surface_v1 proxy.")

(define-var %fractional-scale-preferred-scale-hook
  (make-gliver-hook '%fractional-scale-preferred-scale-hook 3)
  "Invoked when wp_fractional_scale_v1 preferred_scale event is sent by compositor.
Parameters: (DATA PROXY-FRACTIONAL-SCALE SCALE)
  - DATA: Pointer to user context (unused, null in Gliver).
  - PROXY-FRACTIONAL-SCALE: Pointer to wp_fractional_scale_v1 proxy.
  - SCALE: Integer preferred scale numerator with denominator 120 (uint32).")

(define-var *surface-scale-changed-hook*
  (make-gliver-hook '*surface-scale-changed-hook* 2)
  "Invoked when a Wayland surface scale changes via fractional scale protocol.
Parameters: (SURFACE SCALE)
  - SURFACE: Pointer to Wayland wl_surface.
  - SCALE: Float preferred scale factor (e.g. 1.0, 1.25, 2.0).")
