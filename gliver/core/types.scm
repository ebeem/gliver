;;; gliver/core/types.scm --- Core data model for Gliver
;;;
;;; Copyright (C) 2026 Gliver Contributors
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; This module defines the core data model, registries, and entity records for Gliver.
;;; It handles:
;;;  - Registering and executing interactive commands (<command>)
;;;  - Storing hierarchical window management records (<manager-state>, <output>, <seat>,
;;;    <workspace>, <container>, <window>)
;;;  - Generating unique IDs and bitmask tags
;;;  - Implementing basic lookup utilities to find records by proxies, names, and IDs

(define-module (gliver core types)
  #:declarative? #f
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-69)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (system foreign)
  #:use-module (gliver core logs)
  #:use-module (gliver core helpers)
  #:use-module (gliver core hooks)
  #:export (
            <command>
            make-command
            command?
            command-name
            command-procedure
            command-interactive-spec
            command-docstring
            *command-registry*
            command-register!
            define-command
            command-find
            command-all
            command-run
            %command-run-by-string
            command-run-by-name
            <manager-state>
            %make-manager-state
            manager-state?
            manager-outputs
            %manager-outputs-set!
            manager-output-current
            %manager-output-current-set!
            manager-output-previous
            %manager-output-previous-set!
            manager-seats
            %manager-seats-set!
            manager-windows
            %manager-windows-set!
            manager-wl-proxy
            %manager-wl-proxy-set!
            manager-keymaps
            %manager-keymaps-set!
            *manager*
            *window-number-next*
            *container-id-next*
            *output-number-next*
            *workspace-number-next*
            *next-tag-bit*
            manager-window-number-next!
            manager-workspace-number-next!
            manager-output-number-next!
            manager-tag-next!
            container-id-next!
            <output>
            %make-output
            output?
            output-id
            %output-id-set!
            output-name
            output-name-set!
            output-x
            %output-x-set!
            output-y
            %output-y-set!
            output-width
            %output-width-set!
            output-height
            %output-height-set!
            output-workspaces
            %output-workspaces-set!
            output-workspace-current
            %output-workspace-current-set!
            output-workspace-previous
            %output-workspace-previous-set!
            output-wl-output
            %output-wl-output-set!
            output-wl-output-proxy
            %output-wl-output-proxy-set!
            output-wl-proxy
            %output-wl-proxy-set!
            output-wl-ls-proxy
            %output-wl-ls-proxy-set!
            output-wallpaper
            %output-wallpaper-set!
            output-usable-x
            %output-usable-x-set!
            output-usable-y
            %output-usable-y-set!
            output-usable-width
            %output-usable-width-set!
            output-usable-height
            %output-usable-height-set!
            output-statusbar
            %output-statusbar-set!
            output-metadata
            %output-metadata-set!
            output-wl-name
            %output-wl-name-set!
            output-description
            %output-description-set!
            output-scale
            %output-scale-set!
            output-mode-flags
            %output-mode-flags-set!
            output-mode-width
            %output-mode-width-set!
            output-mode-height
            %output-mode-height-set!
            output-mode-refresh
            %output-mode-refresh-set!
            output-physical-width
            %output-physical-width-set!
            output-physical-height
            %output-physical-height-set!
            output-subpixel
            %output-subpixel-set!
            output-make
            %output-make-set!
            output-model
            %output-model-set!
            output-transform
            %output-transform-set!
            output-done?
            %output-done-set!
            make-output
            output-usable-area-set!
            output-usable-area
            output-find-by-proxy
            output-find-by-ls-proxy
            output-find-by-wl-output
            output-find-by-wl-output-proxy
            output-find-by-wl-name
            output-find-by-name
            output-find-by-id
            output-find
            output-wallpaper-set!
            output-statusbar-set!
            output-current
            <seat>
            %make-seat
            seat?
            seat-window-entered
            %seat-window-entered-set!
            seat-window-focused
            %seat-window-focused-set!
            seat-focus-type
            %seat-focus-type-set!
            seat-pointer-op?
            %seat-pointer-op-set!
            seat-wl-seat
            %seat-wl-seat-set!
            seat-wl-proxy
            %seat-wl-proxy-set!
            seat-wl-ls-proxy
            %seat-wl-ls-proxy-set!
            seat-metadata
            %seat-metadata-set!
            make-seat
            seat-find-by-proxy
            seat-find-by-ls-proxy
            <workspace>
            %make-workspace
            workspace?
            workspace-id
            %workspace-id-set!
            workspace-name
            workspace-name-set!
            workspace-tag-mask
            %workspace-tag-mask-set!
            workspace-containers
            %workspace-containers-set!
            workspace-output
            %workspace-output-set!
            workspace-layout
            workspace-layout-set!
            workspace-container-current
            %workspace-container-current-set!
            workspace-container-previous
            %workspace-container-previous-set!
            workspace-wallpaper
            %workspace-wallpaper-set!
            workspace-metadata
            %workspace-metadata-set!
            make-workspace
            workspace-find-by-name
            workspace-wallpaper-set!
            workspace-current
            <container>
            %make-container
            container?
            container-id
            %container-id-set!
            container-workspace
            %container-workspace-set!
            container-windows
            %container-windows-set!
            container-window-current
            %container-window-current-set!
            container-window-previous
            %container-window-previous-set!
            container-x
            %container-x-set!
            container-y
            %container-y-set!
            container-width
            %container-width-set!
            container-height
            %container-height-set!
            container-urgent?
            %container-urgent-set!
            container-wl-node-proxy
            %container-wl-node-proxy-set!
            container-usable-x
            %container-usable-x-set!
            container-usable-y
            %container-usable-y-set!
            container-usable-width
            %container-usable-width-set!
            container-usable-height
            %container-usable-height-set!
            container-metadata
            %container-metadata-set!
            container-usable-area-set!
            container-usable-area
            make-container
            container-find-by-number
            container-current
            <window>
            %make-window
            window?
            window-id
            %window-id-set!
            window-title
            %window-title-set!
            window-app-id
            %window-app-id-set!
            window-class
            %window-class-set!
            window-instance
            %window-instance-set!
            window-container
            %window-container-set!
            window-floating?
            %window-floating-set!
            window-transient?
            %window-transient-set!
            window-marked?
            %window-marked-set!
            window-urgent?
            %window-urgent-set!
            window-height-min
            %window-height-min-set!
            window-height-max
            %window-height-max-set!
            window-height
            %window-height-set!
            window-width-min
            %window-width-min-set!
            window-width-max
            %window-width-max-set!
            window-width
            %window-width-set!
            window-x
            %window-x-set!
            window-y
            %window-y-set!
            window-decoration-hint
            %window-decoration-hint-set!
            window-is-resizing
            %window-is-resizing-set!
            window-capabilities
            %window-capabilities-set!
            window-destroyed?
            %window-destroyed-set!
            window-fullscreen?
            %window-fullscreen-set!
            window-maximized?
            %window-maximized-set!
            window-visible?
            %window-visbile-set!
            window-pid
            %window-pid-set!
            window-parent
            %window-parent-set!
            window-presentation-hint
            %window-presentation-hint-set!
            window-identifier
            %window-identifier-set!
            window-wl-proxy
            %window-wl-proxy-set!
            window-wl-node-proxy
            %window-wl-node-proxy-set!
            window-wl-decoration-above-proxy
            %window-wl-decoration-above-proxy-set!
            window-wl-decoration-below-proxy
            %window-wl-decoration-below-proxy-set!
            window-metadata
            %window-metadata-set!
            make-window
            window-find-by-proxy
            window-find-by-id
            window-current
            window-workspace
            window-output
            *key-modifier-map*
            <key>
            %make-key
            key?
            key-modifiers
            key-keysym
            make-key
            <keymap>
            %make-keymap
            keymap?
            keymap-name
            keymap-bindings
            keymap-passthrough?
            make-keymap
            <keybinding>
            %make-keybinding
            keybinding?
            keybinding-key
            keybinding-action
            keybinding-persist
            keybinding-mode
            keybinding-keymap
            make-keybinding
            *input-device-states*
            <input-device-state>
            %make-input-device-state
            input-device-state?
            input-device-proxy
            input-device-type
            input-device-type-set!
            input-device-name
            input-device-name-set!
            input-device-scroll-factor
            input-device-scroll-factor-set!
            input-device-output
            input-device-output-set!
            input-device-rectangle
            input-device-rectangle-set!
            input-device-libinput-proxy
            input-device-libinput-proxy-set!
            input-device-accel-config
            input-device-accel-config-set!
            input-device-libinput-config
            input-device-libinput-config-set!
            input-device-repeat-rate
            input-device-repeat-rate-set!
            input-device-repeat-delay
            input-device-repeat-delay-set!
            make-input-device-state
            manager-print-tree
))

;;; command record & registry
;;  - name: unique command identifier symbol
;;  - procedure: Guile procedure executing the command logic
;;  - interactive-spec: optional interactive specification list
;;  - docstring: human-readable documentation string describing command behavior
(define-record-type <command>
  (make-command name procedure interactive-spec docstring)
  command?
  (name              command-name)
  (procedure         command-procedure)
  (interactive-spec  command-interactive-spec)
  (docstring         command-docstring))

(define-var *command-registry* (make-hash-table)
            "A registry storing all defined command records <command>.")

(define (command-register! name proc interactive-spec docstring)
  "Register a command with NAME, PROC, INTERACTIVE-SPEC, and DOCSTRING.
Parameters: (NAME PROC INTERACTIVE-SPEC DOCSTRING)
  - NAME: Symbol or string command name.
  - PROC: Procedure executed when command is invoked.
  - INTERACTIVE-SPEC: List of interactive specification arguments.
  - DOCSTRING: String documentation describing the command."
  (hash-table-set! *command-registry* (if (symbol? name) name (string->symbol name))
                   (make-command name proc interactive-spec docstring)))

;;; macro to define a command a and register it
(define-syntax define-command
  (syntax-rules ()
    ;; pattern 1: with the #:interactive keyword
    ((_ (name . args) #:interactive interactive-spec docstring body ...)
     (begin
       (define (name . args)
         body ...)
       (command-register! 'name name 'interactive-spec docstring)))

    ;; pattern 2: without the #:interactive keyword
    ((_ (name . args) docstring body ...)
     (begin
       (define (name . args)
         body ...)
       (command-register! 'name name '() docstring)))))

;; utilities to find commands and run them
(define (command-find name)
  "Find a command by NAME (symbol or string).
Parameters: (NAME)
  - NAME: Symbol or string command name.
Returns <command> record or #f if not found."
  (let ((sym (if (symbol? name) name (string->symbol name))))
    (hash-table-ref/default *command-registry* sym #f)))

(define (command-all)
  "Return a list of all registered command names.
Parameters: None.
Returns list of command name symbols."
  (map car (hash-table->alist *command-registry*)))

(define (command-run cmd . args)
  "Run a command record CMD with ARGS.
Dispatches *command-pre-hook* and *command-post-hook* around execution.
Parameters: (CMD . ARGS)
  - CMD: <command> record to execute.
  - ARGS: List of arguments passed to the command procedure.
Returns procedure result or #f on failure."
  (when (command? cmd)
    (gliver-hook-run! *command-pre-hook* (command-name cmd) args)
    (let ((result (catch #t
                    (lambda () (apply (command-procedure cmd) args))
                    (lambda (key . rest)
                      (log-error "Command ~a error: ~a ~a"
                                 (command-name cmd) key rest)
                      #f))))
      (gliver-hook-run! *command-post-hook* (command-name cmd) args result)
      result)))

(define (%command-run-by-string command . extra-args)
  "Run commands in a space-separated command format e.g. \"workspace-switch 2\".
Parameters: (COMMAND)
  - COMMAND: String command in a space-separated format.
Returns procedure result or #f if command is unknown or fails."
  (and-let* (((string? command))
             (parts    (string-tokenize command))
             ((> (length parts) 1))
             (cmd-name (car parts))
             (cmd-args (cdr parts)))
    (apply command-run-by-name cmd-name (append cmd-args extra-args))))

(define (command-run-by-name name . args)
  "Look up and run command NAME with ARGS.
Supports space-separated command strings (e.g. \"workspace-switch 2\").
Parameters: (NAME . ARGS)
  - NAME: Symbol or string command name.
  - ARGS: List of arguments passed to the command procedure.
Returns procedure result or #f if command is unknown or fails."
  (let ((cmd (command-find name))
        (tokens? (and (string? name)
                      (> (length (string-tokenize name)) 1))))
    (cond
     ;; if command is found by name, run it
     (cmd
      (apply command-run cmd args))
     ;; if command is a space-separated string with arguments
     ;; run it by string
     (tokens?
      (apply %command-run-by-string name args))
     ;; otherwise, log a warning and return #f
     (else
      (log-warn "command: unknown command ~s" name)
      #f))))

;;; window manager global state (<manager-state>)
;;  - outputs: list of all <output> records representing connected screens
;;  - output-current: currently focused <output> record (or #f)
;;  - output-previous: previously focused <output> record (or #f)
;;  - seats: list of active <seat> (input devices)
;;  - windows: flat list of all active <window> records
;;  - wl-proxy: river_window_manager_v1 wayland proxy handle
;;  - keymaps: list of all registered <keymap> instances
(define-record-type <manager-state>
  (%make-manager-state outputs output-current output-previous
                       seats windows wl-proxy keymaps)
  manager-state?
  (outputs                manager-outputs                %manager-outputs-set!)
  (output-current         manager-output-current         %manager-output-current-set!)
  (output-previous        manager-output-previous        %manager-output-previous-set!)
  (seats                  manager-seats                  %manager-seats-set!)
  (windows                manager-windows                %manager-windows-set!)
  (wl-proxy               manager-wl-proxy               %manager-wl-proxy-set!)
  (keymaps                manager-keymaps                %manager-keymaps-set!))


;; singleton global window manager state
(define-var *manager*
  (%make-manager-state '()              ; outputs
                       #f               ; output-current
                       #f               ; output-previous
                       '()              ; seats
                       '()              ; windows
                       %null-pointer    ; wl-proxy
                       '())             ; keymaps
  "Global Gliver window manager state.")

;;; ID generation counters
(define-var *window-number-next* 0
            "Counter for assigning unique window IDs.")
(define-var *container-id-next* 0
            "Counter for assigning unique container IDs.")
(define-var *output-number-next* 0
            "Counter for assigning unique output IDs.")
(define-var *workspace-number-next* 0
            "Counter for assigning unique workspace IDs.")
(define-var *next-tag-bit* 1
            "Bitmask tracker for assigning unique workspace tags.")

(define (manager-window-number-next!)
  "Allocate and return the next unique window ID (integer).
Parameters: None.
Returns next unique integer window ID."
  (set! *window-number-next* (1+ *window-number-next*))
  *window-number-next*)

(define (manager-workspace-number-next!)
  "Allocate and return the next unique workspace ID (integer).
Parameters: None.
Returns next unique integer workspace ID."
  (set! *workspace-number-next* (1+ *workspace-number-next*))
  *workspace-number-next*)

(define (manager-output-number-next!)
  "Allocate and return the next unique output ID (integer).
Parameters: None.
Returns next unique integer output ID."
  (set! *output-number-next* (1+ *output-number-next*))
  *output-number-next*)

(define (manager-tag-next!)
  "Allocate and return the next unique workspace tag bitmask (integer).
Parameters: None.
Returns next unique integer workspace tag bitmask."
  (set! *next-tag-bit* (ash *next-tag-bit* 1))
  *next-tag-bit*)

(define (container-id-next!)
  "Allocate and return the next unique container ID (integer).
Parameters: None.
Returns next unique integer container ID."
  (set! *container-id-next* (1+ *container-id-next*))
  *container-id-next*)

;;; output record (<output>) and helper functions
;;  - id: unique integer identifier
;;  - name: string screen name (e.g. \"output-0\", \"output-1\")
;;  - x, y: compositor coordinates of top-left corner
;;  - width, height: pixel dimensions of output
;;  - workspaces: list of <workspace> records assigned to this screen
;;  - workspace-current: active visible <workspace>
;;  - workspace-previous: previously active <workspace>
;;  - wl-proxy: river_output_v1 proxy
;;  - wl-output: integer object ID of wl_output
;;  - wl-output-proxy: bound wl_output proxy
;;  - wallpaper: output-specific wallpaper path or hex string (or #f)
;;  - usable-x, usable-y, usable-width, usable-height: dimensions after subtracting statusbar/docks/panels
;;  - statusbar: attached statusbar state record (or #f)
;;  - metadata: alist for any metadata to be stored by extensions
;;  - wl-name: hardware connector name string from wl_output (e.g. \"eDP-1\", \"HDMI-A-1\")
;;  - description: human-readable monitor description from wl_output
;;  - scale: integer scaling factor from wl_output (default 1)
;;  - mode-flags: current active mode flags bitfield (1 = current, 2 = preferred)
;;  - mode-width, mode-height: current active mode resolution in hardware pixels (use width & height instead)
;;  - mode-refresh: current active mode vertical refresh rate in mHz
;;  - physical-width, physical-height: physical size in millimeters
;;  - subpixel: subpixel orientation symbol ('unknown, 'horizontal-rgb, etc.)
;;  - make: manufacturer string from wl_output
;;  - model: model string from wl_output
;;  - transform: buffer transform symbol ('normal, '90, etc.)
;;  - done?: boolean indicating if wl_output initial properties have been sent
(define-record-type <output>
  (%make-output id name x y width height workspaces workspace-current
                workspace-previous wl-proxy wl-ls-proxy wl-output wl-output-proxy wallpaper
                usable-x usable-y usable-width usable-height
                statusbar metadata
                wl-name description scale
                mode-flags mode-width mode-height mode-refresh
                physical-width physical-height subpixel make model transform
                done?)
  output?
  (id                 output-id                 %output-id-set!)
  (name               output-name               output-name-set!)
  (x                  output-x                  %output-x-set!)
  (y                  output-y                  %output-y-set!)
  (width              output-width              %output-width-set!)
  (height             output-height             %output-height-set!)
  (workspaces         output-workspaces         %output-workspaces-set!)
  (workspace-current  output-workspace-current  %output-workspace-current-set!)
  (workspace-previous output-workspace-previous %output-workspace-previous-set!)
  (wl-output          output-wl-output          %output-wl-output-set!)
  (wl-output-proxy    output-wl-output-proxy    %output-wl-output-proxy-set!)
  (wl-proxy           output-wl-proxy           %output-wl-proxy-set!)
  (wl-ls-proxy        output-wl-ls-proxy        %output-wl-ls-proxy-set!)
  (wallpaper          output-wallpaper          %output-wallpaper-set!)
  (usable-x           output-usable-x           %output-usable-x-set!)
  (usable-y           output-usable-y           %output-usable-y-set!)
  (usable-width       output-usable-width       %output-usable-width-set!)
  (usable-height      output-usable-height      %output-usable-height-set!)
  (statusbar          output-statusbar          %output-statusbar-set!)
  (metadata           output-metadata           %output-metadata-set!)
  (wl-name            output-wl-name            %output-wl-name-set!)
  (description        output-description        %output-description-set!)
  (scale              output-scale              %output-scale-set!)
  (mode-flags         output-mode-flags         %output-mode-flags-set!)
  (mode-width         output-mode-width         %output-mode-width-set!)
  (mode-height        output-mode-height        %output-mode-height-set!)
  (mode-refresh       output-mode-refresh       %output-mode-refresh-set!)
  (physical-width     output-physical-width     %output-physical-width-set!)
  (physical-height    output-physical-height    %output-physical-height-set!)
  (subpixel           output-subpixel           %output-subpixel-set!)
  (make               output-make               %output-make-set!)
  (model              output-model              %output-model-set!)
  (transform          output-transform          %output-transform-set!)
  (done?              output-done?              %output-done-set!))

(define* (make-output name
                      #:key (id (manager-output-number-next!)) (wl-proxy #f) (wl-ls-proxy #f) (x 0) (y 0) (width 1920) (height 1080)
                      (workspaces '()) (workspace-current #f) (workspace-previous #f) (wl-output #f) (wl-output-proxy #f) (wallpaper #f)
                      (usable-x #f) (usable-y #f) (usable-width #f) (usable-height #f)
                      (statusbar #f) (metadata '())
                      (wl-name #f) (description #f) (scale 1)
                      (mode-flags 0) (mode-width 0) (mode-height 0) (mode-refresh 0)
                      (physical-width 0) (physical-height 0) (subpixel 'unknown) (make #f) (model #f) (transform 'normal)
                      (done? #f))
  "Create a new <output> record with the given NAME.
Other parameters can be provided as keyword arguments.
Returns newly created <output> record."
  (%make-output id name
                x y
                width height
                workspaces workspace-current workspace-previous
                wl-proxy wl-ls-proxy wl-output wl-output-proxy wallpaper
                (or usable-x x)
                (or usable-y y)
                (or usable-width width)
                (or usable-height height)
                statusbar
                metadata
                wl-name description scale
                mode-flags mode-width mode-height mode-refresh
                physical-width physical-height subpixel make model transform
                done?))

(define (output-usable-area-set! output x y width height)
  "Set the usable area coordinates (X, Y) and dimensions (WIDTH, HEIGHT) for OUTPUT.
Parameters: (OUTPUT X Y WIDTH HEIGHT)
  - OUTPUT: <output> record to update.
  - X: Integer horizontal offset in pixels.
  - Y: Integer vertical offset in pixels.
  - WIDTH: Integer usable width in pixels.
  - HEIGHT: Integer usable height in pixels."
  (log-info "Updating usable output area ~a to ~ax~a+(~a+~a)" output width height x y)
  (%output-usable-x-set! output x)
  (%output-usable-y-set! output y)
  (%output-usable-width-set! output width)
  (%output-usable-height-set! output height))

(define (output-usable-area output)
  "Return (values x y width height) of the usable area for OUTPUT.
Parameters: (OUTPUT)
  - OUTPUT: <output> record to query.
Returns 4 values: (values x y width height)."
  (values (output-usable-x output)
          (output-usable-y output)
          (output-usable-width output)
          (output-usable-height output)))

(define (output-find-by-proxy proxy)
  "Look up the <output> record by PROXY address.
Parameters: (PROXY)
  - PROXY: Pointer to river_output_v1 proxy.
Returns matching <output> record or #f."
  (and-let* (((valid-pointer? proxy)))
    (find (lambda (output)
            ;; equals? can compare foreign pointers
            (equal? (output-wl-proxy output) proxy))
          (manager-outputs *manager*))))

(define (output-find-by-ls-proxy ls-proxy)
  "Look up the <output> record by LS-PROXY address.
Parameters: (LS-PROXY)
  - LS-PROXY: Pointer to river_layer_shell_output_v1 proxy.
Returns matching <output> record or #f."
  (and-let* (((valid-pointer? ls-proxy)))
    (find (lambda (output)
            ;; equals? can compare foreign pointers
            (equal? (output-wl-ls-proxy output) ls-proxy))
          (manager-outputs *manager*))))

(define (output-find-by-wl-output object-id)
  "Look up the <output> record by wl_output OBJECT-ID.
Parameters: (OBJECT-ID)
  - OBJECT-ID: Integer Wayland object ID.
Returns matching <output> record or #f."
  (and (number? object-id)
       (find (lambda (out) (equal? (output-wl-output out) object-id))
             (manager-outputs *manager*))))

(define (output-find-by-wl-output-proxy proxy)
  "Look up the <output> record by wl_output PROXY.
Parameters: (PROXY)
  - PROXY: Pointer to wl_output proxy.
Returns matching <output> record or #f."
  (and-let* (((valid-pointer? proxy)))
    (find (lambda (out) (equal? (output-wl-output-proxy out) proxy))
          (manager-outputs *manager*))))

(define (output-find-by-wl-name target-wl-name)
  "Find an <output> record by its hardware TARGET-WL-NAME string.
Parameters: (TARGET-WL-NAME)
  - TARGET-WL-NAME: String hardware connector name (e.g. \"eDP-1\").
Returns matching <output> record or #f."
  (find (lambda (s) (and (output-wl-name s)
                         (string=? (output-wl-name s) target-wl-name)))
        (manager-outputs *manager*)))

(define (output-find-by-name target-name)
  "Find an <output> record by its TARGET-NAME string.
Parameters: (TARGET-NAME)
  - TARGET-NAME: String output name.
Returns matching <output> record or #f."
  (find (lambda (s) (string=? (output-name s) target-name))
        (manager-outputs *manager*)))

(define (output-find-by-id target-id)
  "Find an <output> record by its integer TARGET-ID.
Parameters: (TARGET-ID)
  - TARGET-ID: Integer output identifier.
Returns matching <output> record or #f."
  (find (lambda (output) (= (output-id output) target-id))
        (manager-outputs *manager*)))

(define* (output-find #:optional (output #f))
  "Resolve OUTPUT specification into an <output> record, defaulting to the current output.
Parameters: ([OUTPUT #f])
  - OUTPUT: <output> record, string, integer, pointer, or #f; output specification.
Returns matching <output> record or #f."
  (cond
   ((not output) (output-current))
   ((output? output) output)
   ((string? output)
    (or (output-find-by-name output)
        (output-find-by-wl-name output)))
   ((number? output)
    (or (output-find-by-id output)
        (output-find-by-wl-output output)))
   ((valid-pointer? output)
    (or (output-find-by-proxy output)
        (output-find-by-wl-output-proxy output)
        (output-find-by-ls-proxy output)))
   (else #f)))

(define (output-wallpaper-set! output wallpaper)
  "Set the WALLPAPER for OUTPUT.
Parameters: (OUTPUT WALLPAPER)
  - OUTPUT: <output> record to update.
  - WALLPAPER: String path, hex color string, or symbol mode (or #f)."
  (%output-wallpaper-set! output wallpaper)
  (gliver-hook-run! *output-wallpaper-changed-hook* output wallpaper))

(define (output-statusbar-set! output statusbar)
  "Set the statusbar for OUTPUT.
Parameters: (OUTPUT STATUSBAR)
  - OUTPUT: <output> record to update.
  - STATUSBAR: <statusbar> record to attach."
  (%output-statusbar-set! output statusbar)
  (gliver-hook-run! *output-statusbar-changed-hook* output statusbar))

(define (output-current)
  "Return the currently active <output> record from *manager*, or #f.
Parameters: None.
Returns currently active <output> record from *manager*, or #f."
  (manager-output-current *manager*))

;;; seat record (<seat>) and helper functions
;;  - window-entered: <window> currently under pointer
;;  - window-focused: <window> currently holding keyboard focus
;;  - focus-type: Symbol focus type ('exclusive 'non-exclusive 'none)
;;  - pointer-op?: boolean indicating whether an interactive pointer drag/resize operation is active
;;  - wl-seat: integer object ID of wl_seat
;;  - wl-proxy: river_seat_v1 proxy handle
;;  - wl-ls-proxy: river_layer_shell_seat_v1 proxy handle
;;  - metadata: alist for any metadata to be stored by extensions
(define-record-type <seat>
  (%make-seat window-entered window-focused focus-type wl-proxy wl-seat wl-ls-proxy metadata)
  seat?
  (window-entered     seat-window-entered     %seat-window-entered-set!)
  (window-focused     seat-window-focused     %seat-window-focused-set!)
  (focus-type         seat-focus-type         %seat-focus-type-set!)
  (pointer-op?        seat-pointer-op?        %seat-pointer-op-set!)
  (wl-seat            seat-wl-seat            %seat-wl-seat-set!)
  (wl-proxy           seat-wl-proxy           %seat-wl-proxy-set!)
  (wl-ls-proxy        seat-wl-ls-proxy        %seat-wl-ls-proxy-set!)
  (metadata           seat-metadata           %seat-metadata-set!))

(define* (make-seat #:key (wl-proxy #f) (wl-seat #f)
                    (window-entered #f) (window-focused #f)
                    (focus-type 'none) (wl-ls-proxy #f)
                    (metadata '()))
  "Create a new <seat> record.
Returns newly created <seat> record."
  (%make-seat window-entered window-focused focus-type wl-proxy wl-seat wl-ls-proxy metadata))

(define (seat-find-by-proxy proxy)
  "Look up the <seat> record by PROXY address.
Parameters: (PROXY)
  - PROXY: Pointer to river_seat_v1 proxy.
Returns matching <seat> record or #f."
  (and-let* (((valid-pointer? proxy)))
    (find (lambda (seat)
            ;; equals? can compare foreign pointers
            (equal? (seat-wl-proxy seat) proxy))
          (manager-seats *manager*))))

(define (seat-find-by-ls-proxy ls-proxy)
  "Look up the <seat> record by LS-PROXY address.
Parameters: (LS-PROXY)
  - LS-PROXY: Pointer to river_layer_shell_seat_v1 proxy.
Returns matching <seat> record or #f."
  (and-let* (((valid-pointer? ls-proxy)))
    (find (lambda (seat)
            ;; equals? can compare foreign pointers
            (equal? (seat-wl-ls-proxy seat) ls-proxy))
          (manager-seats *manager*))))

;;; workspace record (<workspace>) and helpers
;;  - id: unique integer workspace identifier
;;  - name: user-visible workspace label
;;  - tag-mask: bitmask identifier for Wayland tag routing
;;  - containers: ordered list of <container> records in this workspace
;;  - output: parent <output> record
;;  - layout: alist or symbol specifying tiling layout ('manual, 'tiled, etc.)
;;  - container-current: currently focused <container>
;;  - container-previous: previously focused <container>
;;  - wallpaper: workspace-specific wallpaper override
;;  - metadata: alist for any metadata to be stored by extensions (wallpaper should be here)
(define-record-type <workspace>
  (%make-workspace id name tag-mask containers output
                   layout container-current container-previous wallpaper metadata)
  workspace?
  (id                   workspace-id                   %workspace-id-set!)
  (name                 workspace-name                 workspace-name-set!)
  (tag-mask             workspace-tag-mask             %workspace-tag-mask-set!)
  (containers           workspace-containers           %workspace-containers-set!)
  (output               workspace-output               %workspace-output-set!)
  (layout               workspace-layout               workspace-layout-set!)
  (container-current    workspace-container-current    %workspace-container-current-set!)
  (container-previous   workspace-container-previous   %workspace-container-previous-set!)
  (wallpaper            workspace-wallpaper            %workspace-wallpaper-set!)
  (metadata             workspace-metadata             %workspace-metadata-set!))

(define* (make-workspace #:key
                         (id (manager-workspace-number-next!))
                         (name "workspace")
                         (tag-mask (manager-tag-next!))
                         (containers '())
                         (output #f)
                         (layout '((layout . manual)
                                   (layout-type . manual)
                                   (split-ratio . 0.5)
                                   (inner-gap . #f)
                                   (outer-gap . #f)))
                         (wallpaper #f)
                         (metadata '()))
  "Create a new <workspace> record.
Returns newly created <workspace> record."
  (%make-workspace id name tag-mask containers
                   output layout #f #f wallpaper metadata))

(define (workspace-find-by-name name)
  "Find a workspace by NAME on the current output.
Parameters: (NAME)
  - NAME: String workspace name.
Returns matching <workspace> record or #f."
  (find (lambda (g) (string=? (workspace-name g) name))
        (output-workspaces (output-current))))

(define (workspace-wallpaper-set! workspace wallpaper)
  "Set the wallpaper for WORKSPACE.
Parameters: (WORKSPACE WALLPAPER)
  - WORKSPACE: <workspace> record to update.
  - WALLPAPER: String path, hex color string, or symbol mode (or #f)."
  (%workspace-wallpaper-set! workspace wallpaper)
  (gliver-hook-run! *workspace-wallpaper-changed-hook* workspace wallpaper))

(define (workspace-current)
  "Return the currently active <workspace> on the focused output, or #f.
Parameters: None.
Returns currently active <workspace> on focused output, or #f."
  (and-let* ((output (output-current))
             (workspace (output-workspace-current output)))
    workspace))

;;; container record (<container>)
;;  - id: unique integer container identifier
;;  - workspace: parent <workspace> record
;;  - windows: ordered list of <window> records inside this container slot
;;  - window-current: active focused <window> in container
;;  - window-previous: previously active <window> in container
;;  - x, y: physical top-left pixel coordinates on screen
;;  - width, height: physical outer dimensions of the container
;;  - urgent?: boolean indicating if any child window is urgent
;;  - wl-node-proxy: river_wm_node_v1 proxy handle
;;  - usable-x, usable-y, usable-width, usable-height: inner area available for window content (after tabs/borders)
;;  - metadata: alist for any metadata to be stored by extensions
(define-record-type <container>
  (%make-container id workspace windows window-current window-previous
                   x y width height
                   urgent?
                   wl-node-proxy
                   usable-x usable-y usable-width usable-height metadata)
  container?
  (id                 container-id                 %container-id-set!)
  (workspace          container-workspace          %container-workspace-set!)
  (windows            container-windows            %container-windows-set!)
  (window-current     container-window-current     %container-window-current-set!)
  (window-previous    container-window-previous    %container-window-previous-set!)
  (x                  container-x                  %container-x-set!)
  (y                  container-y                  %container-y-set!)
  (width              container-width              %container-width-set!)
  (height             container-height             %container-height-set!)
  (urgent?            container-urgent?            %container-urgent-set!)
  (wl-node-proxy      container-wl-node-proxy      %container-wl-node-proxy-set!)
  (usable-x           container-usable-x           %container-usable-x-set!)
  (usable-y           container-usable-y           %container-usable-y-set!)
  (usable-width       container-usable-width       %container-usable-width-set!)
  (usable-height      container-usable-height      %container-usable-height-set!)
  (metadata           container-metadata           %container-metadata-set!))

(define (container-usable-area-set! container x y width height)
  "Set the usable area coordinates (X, Y) and dimensions (WIDTH, HEIGHT) for CONTAINER.
Parameters: (CONTAINER X Y WIDTH HEIGHT)
  - CONTAINER: <container> record to update.
  - X: Integer horizontal offset in pixels.
  - Y: Integer vertical offset in pixels.
  - WIDTH: Integer usable width in pixels.
  - HEIGHT: Integer usable height in pixels."
  (%container-usable-x-set! container (inexact->exact (floor x)))
  (%container-usable-y-set! container (inexact->exact (floor y)))
  (%container-usable-width-set! container (max 0 (inexact->exact (floor width))))
  (%container-usable-height-set! container (max 0 (inexact->exact (floor height)))))

(define (container-usable-area container)
  "Return (values x y width height) of the usable area for CONTAINER.
Parameters: (CONTAINER)
  - CONTAINER: <container> record to query.
Returns 4 values: (values x y width height)."
  (values (container-usable-x container)
          (container-usable-y container)
          (container-usable-width container)
          (container-usable-height container)))

(define* (make-container #:key (workspace #f) (x 0) (y 0) (width 0) (height 0)
                         (urgent? #f) (wl-node-proxy #f) (usable-x #f)
                         (usable-y #f) (usable-width #f) (usable-height #f) (metadata '()))
  "Create a new <container> record.
Returns newly created <container> record."
  (%make-container (container-id-next!) workspace '() #f #f
                   (inexact->exact (floor x))
                   (inexact->exact (floor y))
                   (inexact->exact (floor width))
                   (inexact->exact (floor height))
                   urgent?
                   wl-node-proxy
                   (or usable-x x)
                   (or usable-y y)
                   (or usable-width width)
                   (or usable-height height)
                   metadata))

(define (container-find-by-number n workspace)
  "Find container with ID integer N in WORKSPACE.
Parameters: (N WORKSPACE)
  - N: Integer container ID.
  - WORKSPACE: <workspace> record to search in.
Returns matching <container> record or #f."
  (find (lambda (f) (= (container-id f) n))
        (workspace-containers workspace)))

(define (container-current)
  "Return the currently focused container in the active workspace, or #f.
Parameters: None.
Returns currently focused <container> in active workspace, or #f."
  (and-let* ((workspace (workspace-current))
             (container (workspace-container-current workspace)))
    container))

;;; window record (<window>) and helpers
;;  - id: unique integer window ID
;;  - title: application window title string
;;  - app-id: application ID string (e.g. \"foot\", \"firefox\")
;;  - class: legacy XWayland window class and instance strings
;;  - container: parent <container> record
;;  - floating?, transient?, marked?, urgent?: window state flags (all unused currently)
;;  - height-min, height-max, height, width-min, width-max, width, x, y: geometry & sizing hints
;;  - decoration-hint: client or server decoration mode hint
;;  - is-resizing: boolean flag set during interactive resizing
;;  - capabilities: supported protocol capabilities bitmask
;;  - destroyed?: #t if window is destroyed, some calls occur after window is removed before it's cleaned
;;  - fullscreen?: #t if window is currently in fullscreen mode
;;  - maximized?: #t if window is currently maximized (planned for floating)
;;  - visible?: #t if window is currently visible
;;  - pid: process ID of client process
;;  - parent: parent <window> record for sub windows (e.g. popups)
;;  - presentation-hint: presentation mode hint (vsync/async)
;;  - identifier: unique compositor surface identifier
;;  - wl-proxy: river_window_v1 proxy
;;  - wl-node-proxy: river_wm_node_v1 proxy
;;  - wl-decoration-above, wl-decoration-below: decoration surface proxies
;;  - metadata: alist for any metadata to be stored by extensions
(define-record-type <window>
  (%make-window id title app-id class instance container
                floating? transient? marked? urgent?
                height-min height-max height width-min width-max width x y
                decoration-hint is-resizing capabilities destroyed? fullscreen?
                maximized? visible? pid parent presentation-hint identifier
                wl-proxy wl-node-proxy wl-decoration-above wl-decoration-below metadata)
  window?
  (id                   window-id                           %window-id-set!)
  (title                window-title                        %window-title-set!)
  (app-id               window-app-id                       %window-app-id-set!)
  (class                window-class                        %window-class-set!)
  (instance             window-instance                     %window-instance-set!)
  (container            window-container                    %window-container-set!)
  (floating?            window-floating?                    %window-floating-set!)
  (transient?           window-transient?                   %window-transient-set!)
  (marked?              window-marked?                      %window-marked-set!)
  (urgent?              window-urgent?                      %window-urgent-set!)
  (height-min           window-height-min                   %window-height-min-set!)
  (height-max           window-height-max                   %window-height-max-set!)
  (height               window-height                       %window-height-set!)
  (width-min            window-width-min                    %window-width-min-set!)
  (width-max            window-width-max                    %window-width-max-set!)
  (width                window-width                        %window-width-set!)
  (x                    window-x                            %window-x-set!)
  (y                    window-y                            %window-y-set!)
  (decoration-hint      window-decoration-hint              %window-decoration-hint-set!)
  (is-resizing          window-is-resizing                  %window-is-resizing-set!)
  (capabilities         window-capabilities                 %window-capabilities-set!)
  (destroyed?           window-destroyed?                   %window-destroyed-set!)
  (fullscreen?          window-fullscreen?                  %window-fullscreen-set!)
  (maximized?           window-maximized?                   %window-maximized-set!)
  (visible?             window-visible?                     %window-visbile-set!)
  (pid                  window-pid                          %window-pid-set!)
  (parent               window-parent                       %window-parent-set!)
  (presentation-hint    window-presentation-hint            %window-presentation-hint-set!)
  (identifier           window-identifier                   %window-identifier-set!)
  (wl-proxy             window-wl-proxy                     %window-wl-proxy-set!)
  (wl-node-proxy        window-wl-node-proxy                %window-wl-node-proxy-set!)
  (wl-decoration-above  window-wl-decoration-above-proxy    %window-wl-decoration-above-proxy-set!)
  (wl-decoration-below  window-wl-decoration-below-proxy    %window-wl-decoration-below-proxy-set!)
  (metadata             window-metadata                     %window-metadata-set!))

(define* (make-window #:key
                      (id (manager-window-number-next!))
                      (title "") (app-id "") (class "")
                      (instance "") (container #f)
                      (floating? #f) (transient? #f)
                      (marked? #f) (urgent? #f)
                      (height-min #f) (height-max #f) (height #f)
                      (width-min #f) (width-max #f) (width #f) (x 0) (y 0)
                      (decoration-hint #f) (is-resizing #f)
                      (capabilities '()) (destroyed? #f) (fullscreen? #f) (maximized? #f)
                      (visible? #t) (pid #f) (parent #f) (presentation-hint #f)
                      (identifier #f) (wl-proxy #f) (wl-node-proxy #f)
                      (wl-decoration-above #f) (wl-decoration-below #f) (metadata '()))
  "Create a new <window> record with default or keyword values.
Returns newly created <window> record."
  (%make-window id title app-id class instance container
                floating? transient? marked? urgent?
                height-min height-max height width-min width-max width x y
                decoration-hint is-resizing capabilities destroyed? fullscreen?
                maximized? visible? pid parent presentation-hint identifier
                wl-proxy wl-node-proxy wl-decoration-above wl-decoration-below metadata))

(define (window-find-by-proxy proxy)
  "Look up the <window> record by PROXY address.
Parameters: (PROXY)
  - PROXY: Pointer to river_window_v1 proxy.
Returns matching <window> record or #f."
  (and-let* (((valid-pointer? proxy)))
    (find (lambda (window)
            ;; equals? can compare foreign pointers
            (equal? (window-wl-proxy window) proxy))
          (manager-windows *manager*))))

(define (window-find-by-id id)
  "Find a window by its integer ID.
Parameters: (ID)
  - ID: Integer window ID.
Returns matching <window> record or #f."
  (find (lambda (w) (= (window-id w) id))
        (manager-windows *manager*)))

(define (window-current)
  "Return the currently focused <window> in the active container, or #f.
Parameters: None.
Returns currently focused <window> in active container, or #f."
  (and-let* ((container (container-current))
             (window (container-window-current container)))
    window))

(define (window-workspace window)
  "Return the parent <workspace> of WINDOW, or #f.
Parameters: (WINDOW)
  - WINDOW: <window> record to query.
Returns parent <workspace> of WINDOW, or #f."
  (container-workspace (window-container window)))

(define (window-output window)
  "Return the parent <output> of WINDOW, or #f.
Parameters: (WINDOW)
  - WINDOW: <window> record to query.
Returns parent <output> of WINDOW, or #f."
  (workspace-output (window-workspace window)))

;;; key representation record (<key>)
;;  - modifiers: list of modifier symbols (e.g. '(Control Alt))
;;  - keysym: keysym symbol or character (e.g. 'Return, 't)
(define-var *key-modifier-map*
  '(("C" . Control)
    ("M" . Alt)
    ("s" . Super)
    ("S" . Shift)
    ("H" . Hyper))
  "Mapping from modifier prefix string to modifier symbol.")

(define-record-type <key>
  (%make-key modifiers keysym)
  key?
  (modifiers key-modifiers)
  (keysym    key-keysym))

(define (make-key modifiers keysym)
  "Create a new key with MODIFIERS and KEYSYM.
NOTE: user will probably want to use `kbd` instead.
Returns newly created <key> record."
  (define (%modifier-weight m)
    "Sort modifiers by *key-modifier-map* order."
    (or (list-index (lambda (pair)
                      (eq? (cdr pair) m))
                    *key-modifier-map*)
        99))

  (define (%modifier<? a b)
    "Return #t if modifier A is less than B in weight."
    (< (%modifier-weight a)
       (%modifier-weight b)))

  (%make-key (sort modifiers %modifier<?) keysym))

;;; keymap representation record (<keymap>)
;;  - name: keymap identifier symbol (e.g. '*top-map*, '*root-map*, etc.)
;;  - bindings: hash table mapping key string to <keybinding> record
;;  - passthrough?: boolean indicating if unbound keys pass through to focused window
(define-record-type <keymap>
  (%make-keymap name bindings passthrough?)
  keymap?
  (name         keymap-name)
  (bindings     keymap-bindings)
  (passthrough? keymap-passthrough?))

(define* (make-keymap name #:key (passthrough? #f))
  "Create and return a new <keymap> named NAME."
  (let ((sym (if (symbol? name) name (string->symbol name))))
    (%make-keymap sym (make-hash-table string=? string-hash) passthrough?)))

;;; key binding record (<keybinding>)
;;  - key: <key> record representing modifiers and keysym
;;  - action: procedure, command name (symbol/string), command list, or <keymap>
;;  - persist: boolean flag indicating whether keymap stays active after key press
;;  - mode: symbol indicating the mode/submap ('*top-map*, '*root-map*, etc.)
;;  - keymap: owning <keymap> record (optional)
(define-record-type <keybinding>
  (%make-keybinding key action persist mode keymap)
  keybinding?
  (key      keybinding-key)
  (action   keybinding-action)
  (persist  keybinding-persist)
  (mode     keybinding-mode)
  (keymap   keybinding-keymap))

(define* (make-keybinding key action persist #:optional mode keymap)
  "Create a new <keybinding> record."
  (%make-keybinding key action persist mode keymap))

;;; input device state record (<input-device-state>) & global registry
;;  - proxy: river_input_device_v1 Wayland proxy
;;  - type: device type symbol ('keyboard, 'pointer, 'touch, 'tablet, or #f)
;;  - name: device name string (or #f)
;;  - scroll-factor: configured scroll factor multiplier (or #f)
;;  - output: mapped <output> record (or #f)
;;  - rectangle: mapped rectangle list (x y width height) (or #f)
;;  - libinput-proxy: associated river_libinput_device_v1 Wayland proxy (or #f)
;;  - accel-config: river_libinput_accel_v1 proxy (or #f)
;;  - libinput-config: alist of reported libinput properties
;;  - repeat-rate: configured keyboard repeat rate in repeats/sec (or #f)
;;  - repeat-delay: configured keyboard repeat delay in milliseconds (or #f)
(define-var *input-device-states* '()
            "List of active <input-device-state> instances.")

(define-record-type <input-device-state>
  (%make-input-device-state proxy type name scroll-factor output rectangle
                            libinput-proxy accel-config libinput-config
                            repeat-rate repeat-delay)
  input-device-state?
  (proxy           input-device-proxy)
  (type            input-device-type            input-device-type-set!)
  (name            input-device-name            input-device-name-set!)
  (scroll-factor   input-device-scroll-factor   input-device-scroll-factor-set!)
  (output          input-device-output          input-device-output-set!)
  (rectangle       input-device-rectangle       input-device-rectangle-set!)
  (libinput-proxy  input-device-libinput-proxy  input-device-libinput-proxy-set!)
  (accel-config    input-device-accel-config    input-device-accel-config-set!)
  (libinput-config input-device-libinput-config input-device-libinput-config-set!)
  (repeat-rate     input-device-repeat-rate     input-device-repeat-rate-set!)
  (repeat-delay    input-device-repeat-delay    input-device-repeat-delay-set!))

(define* (make-input-device-state proxy type name scroll-factor output rectangle
                                  #:optional (libinput-proxy #f)
                                  (accel-config #f)
                                  (libinput-config '())
                                  (repeat-rate #f)
                                  (repeat-delay #f))
  "Create a new <input-device-state> record."
  (%make-input-device-state proxy type name scroll-factor output rectangle
                            libinput-proxy accel-config libinput-config
                            repeat-rate repeat-delay))

(set-record-type-printer!
 <manager-state>
 (lambda (out port)
   (format port "#<manager proxy=~s outputs=~a keymaps=~a>"
           (manager-wl-proxy out)
           (length (manager-outputs out))
           (length (manager-keymaps out)))))

(set-record-type-printer!
 <output>
 (lambda (out port)
   (format port "#<output name=~s wl-name=~s pos=~ax~a+~a+~a usable=~ax~a+~a+~a workspaces=~a current-workspace=~a prev-workspace=~a>"
           (output-name out) (output-wl-name out)
           (output-width out) (output-height out)
           (output-x out) (output-y out)
           (output-usable-width out) (output-usable-height out)
           (output-usable-x out) (output-usable-y out)
           (length (output-workspaces out))
           (if (output-workspace-current out) (workspace-id (output-workspace-current out)) #f)
           (if (output-workspace-previous out) (workspace-id (output-workspace-previous out)) #f))))

(set-record-type-printer!
 <seat>
 (lambda (s port)
   (format port "#<seat ~a (~a window)>"
           (seat-wl-proxy s)
           (seat-window-focused s))))

(set-record-type-printer!
 <workspace>
 (lambda (g port)
   (format port "#<workspace id=~a name=~s container-current-id=~a, container-previous-id=~a tag=~a layout=~a>"
           (workspace-id g)
           (workspace-name g)
           (if (workspace-container-current g) (container-id (workspace-container-current g)) #f)
           (if (workspace-container-previous g) (container-id (workspace-container-previous g)) #f)
           (workspace-tag-mask g)
           (assq-ref (workspace-layout g) 'layout))))

(set-record-type-printer!
 <container>
 (lambda (f port)
   (format port "#<container id=~a pos=~ax~a+~a+~a usable=~ax~a+~a+~a wins=~a current-win=~a prev-win=~a>"
           (container-id f)
           (container-width f) (container-height f)
           (container-x f) (container-y f)
           (container-usable-width f) (container-usable-height f)
           (container-usable-x f) (container-usable-y f)
           (length (container-windows f))
           (if (container-window-current f) (window-id (container-window-current f)) #f)
           (if (container-window-previous f) (window-id (container-window-previous f)) #f))))

(set-record-type-printer!
 <window>
 (lambda (window port)
   (format port "#<window id=~a proxy=~a app-id=~s visible=~a pos=~ax~a@~ax~a container=~a>"
           (window-id window)
           (window-wl-proxy window)
           (window-app-id window)
           (window-visible? window)
           (window-width window)
           (window-height window)
           (window-x window)
           (window-y window)
           (if (window-container window) (container-id (window-container window)) #f))))

(set-record-type-printer!
 <key>
 (lambda (k port)
   (format port "#<key modifiers=~a keysym=~a>"
           (key-modifiers k)
           (key-keysym k))))

(set-record-type-printer!
 <keymap>
 (lambda (km port)
   (format port "#<keymap name=~s bindings=~a passthrough?=~a>"
           (keymap-name km)
           (hash-table-size (keymap-bindings km))
           (keymap-passthrough? km))))

(set-record-type-printer!
 <keybinding>
 (lambda (b port)
   (format port "#<keybinding key=~a action=~a mode=~a persist=~a>"
           (keybinding-key b)
           (keybinding-action b)
           (keybinding-mode b)
           (keybinding-persist b))))

(set-record-type-printer!
 <input-device-state>
 (lambda (dev port)
   (format port "#<input-device-state type=~a name=~s proxy=~a libinput=~a>"
           (input-device-type dev)
           (input-device-name dev)
           (input-device-proxy dev)
           (input-device-libinput-proxy dev))))

(define* (manager-print-tree #:optional (manager *manager*))
  "Return the MANAGER state tree in a hierarchical formatted string.
Parameters: ([MANAGER])
  - MANAGER: <manager-state> record (default *manager*).
Returns formatted string hierarchy of the manager state tree."
  (with-output-to-string
    (lambda ()
      (define (print-branch prefix item)
        (format #t "~a▸ ~a~%" prefix item))
      (print-branch "" manager)
      (for-each
       (lambda (output)
         (print-branch "  └─" output)
         (for-each
          (lambda (workspace)
            (print-branch "    └─" workspace)
            (for-each
             (lambda (container)
               (print-branch "      └─" container)
               (for-each
                (lambda (window)
                  (print-branch "        └─" window))
                (container-windows container)))
             (workspace-containers workspace)))
          (output-workspaces output)))
       (manager-outputs manager)))))
