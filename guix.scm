(use-modules
  (guix build-system gnu)
  (guix packages)
  (guix download)
  (guix gexp)
  (guix git)
  (guix licenses)
  (gnu packages freedesktop)
  (gnu packages gtk)
  (gnu packages gnome)
  (gnu packages guile)
  (gnu packages pkg-config)
  (gnu packages window-management)
  (gnu packages xdisorg)
  (gnu packages zig-xyz))

(define-public gliver
  (package
    (name "gliver")
    (version "master")
    (source
     (git-checkout (url (dirname (current-filename)))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags #~(list (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'install 'patch-desktop-file
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (string-append #$output
                                          "/share/wayland-sessions/"
                                          "gliver.desktop")
                (("Exec=river -c gliver")
                 (string-append
                  "Exec=" (assoc-ref inputs "river") "/bin/river -c " #$output
                  "/bin/gliver"))))))))
    (native-inputs (list pkg-config))
    (inputs (list guile-3.0-latest
                  guile-cairo
                  librsvg
                  libxkbcommon
                  pango
                  river
                  wayland
                  wayland-protocols))
    (native-search-paths
     (list (search-path-specification
             (variable "GUILE_LOAD_PATH")
             (files '("share/guile/site/3.0")))
           (search-path-specification
             (variable "GUILE_LOAD_COMPILED_PATH")
             (files '("lib/guile/3.0/site-ccache"
                      "share/guile/site/3.0")))
           (search-path-specification
             (variable "GUILE_EXTENSIONS_PATH")
             (files '("lib/guile/3.0/extensions")))))
    (synopsis "A guile scheme wayland window manager based on river")
    (description "Gliver brings the keyboard-driven, manual-tiling workflow of StumpWM
to Wayland, using River as the compositor backend and GNU Guile Scheme
as the extension language. It attempts to be highly customizable while
relying entirely on the keyboard for input.")
    (home-page "https://codeberg.org/ebeem/gliver")
    (license gpl3+)))

gliver
