# Gliver Makefile
#
# Targets:
#   make          - compile Guile modules
#   make test     - run test suite
#   make install  - install to PREFIX
#   make clean    - remove build artifacts
#   make gen      - regenerate protocol bindings

PREFIX     ?= /usr
BINDIR     ?= $(PREFIX)/bin
GUILEDIR   ?= $(PREFIX)/share/guile/site/3.0
GUILECCDIR ?= $(PREFIX)/lib/guile/3.0/site-ccache
SESSIONDIR ?= $(PREFIX)/share/wayland-sessions
GUILE      ?= guile
GUILD      ?= guild
PKG_CONFIG ?= pkg-config

# allow user to specify a target build architecture
# and supply extra arguments to guild invocations
TARGET ?=
GUILD_EXTRA_ARGS ?= # default -W and -O arguments
GUILD_ARGS = $(if $(TARGET),--target=$(TARGET)) $(GUILD_EXTRA_ARGS)

# export local paths so all make commands and spawned scripts resolve local modules first
export GUILE_LOAD_PATH := $(CURDIR):$(GUILE_LOAD_PATH)
export GUILE_LOAD_COMPILED_PATH := $(CURDIR)/build:$(GUILE_LOAD_COMPILED_PATH)
export PATH := $(CURDIR)/bin:$(PATH)

LIBXKBCOMMON_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir xkbcommon)
LIBWAYLAND_CLIENT_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir wayland-client)
LIBPANGO_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir pango)
LIBPANGOCAIRO_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir pangocairo)
LIBGOBJECT_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir gobject-2.0)
LIBRSVG_LIBDIR = $(shell $(PKG_CONFIG) --variable libdir librsvg-2.0)

MODULES =	gliver/config.scm \
			gliver/core/ffi.scm \
			gliver/core/logs.scm \
			gliver/core/helpers.scm \
			gliver/core/hooks.scm \
			gliver/core/types.scm \
			gliver/core/config.scm \
			gliver/core-base.scm \
			gliver/deps/libc.scm \
			gliver/deps/color.scm \
			gliver/deps/dbus.scm \
			gliver/deps/librsvg.scm \
			gliver/deps/libxkbcommon.scm \
			gliver/deps/pango.scm \
			gliver/wayland/client.scm \
			gliver/wayland/gen/fractional-scale-v1.scm \
			gliver/wayland/gen/viewporter.scm \
			gliver/wayland/gen/wayland.scm \
			gliver/wayland/gen/xdg-shell.scm \
			gliver/wayland/gen/river-input-management-v1.scm \
			gliver/wayland/gen/river-layer-shell-v1.scm \
			gliver/wayland/gen/river-libinput-config-v1.scm \
			gliver/wayland/gen/river-window-management-v1.scm \
			gliver/wayland/gen/river-xkb-bindings-v1.scm \
			gliver/wayland/gen/river-xkb-config-v1.scm \
			gliver/wayland/gen/wlr-layer-shell-unstable-v1.scm \
			gliver/river/connector.scm \
			gliver/river/window-manager.scm \
			gliver/river/wm-seat-manager.scm \
			gliver/river/wm-output-manager.scm \
			gliver/river/wm-window-manager.scm \
			gliver/river/wm-node-manager.scm \
			gliver/river/wm-decoration-manager.scm \
			gliver/river/wm-shell-surface-manager.scm \
			gliver/river/xkb-bindings-manager.scm \
			gliver/river/xkb-config-manager.scm \
			gliver/river/layer-shell-manager.scm \
			gliver/river/input-manager.scm \
			gliver/river/libinput-manager.scm \
			gliver/river/wlr-layer-shell.scm \
			gliver/river/fractional-scale-manager.scm \
			gliver/river/viewporter-manager.scm \
			gliver/river.scm \
			gliver/core/key.scm \
			gliver/core/keymap.scm \
			gliver/core/keybinding.scm \
			gliver/core/seat.scm \
			gliver/core/window.scm \
			gliver/core/container.scm \
			gliver/core/output.scm \
			gliver/core/surface.scm \
			gliver/core/workspace.scm \
			gliver/core/shell.scm \
			gliver/core/keyboard.scm \
			gliver/core/libinput.scm \
			gliver/core/input.scm \
			gliver/core.scm \
			gliver/contrib/commands.scm \
			gliver/contrib/commands/container.scm \
			gliver/contrib/commands/media.scm \
			gliver/contrib/commands/output.scm \
			gliver/contrib/commands/window.scm \
			gliver/contrib/commands/workspace.scm \
			gliver/contrib/commands/shell.scm \
			gliver/contrib/commands/help.scm \
			gliver/contrib/commands/keybindings.scm \
			gliver/contrib/commands/keyboard.scm \
			gliver/contrib/commands/desktop.scm \
			gliver/contrib/debug/ipc-server.scm \
			gliver/contrib/debug/repl-server.scm \
			gliver/contrib/utils/systemd.scm \
			gliver/contrib/utils/xdg-desktop.scm \
			gliver/contrib/ui/gleui/base/surface.scm \
			gliver/contrib/ui/gleui/base/shm.scm \
			gliver/contrib/ui/gleui/base/draw.scm \
			gliver/contrib/ui/gleui/base/theme.scm \
			gliver/contrib/ui/gleui/base/text.scm \
			gliver/contrib/ui/gleui/base/icons.scm \
			gliver/contrib/ui/gleui/base/repeat.scm \
			gliver/contrib/ui/gleui/base/pointer.scm \
			gliver/contrib/ui/gleui/base.scm \
			gliver/contrib/ui/gleui/widgets/engine.scm \
			gliver/contrib/ui/gleui/widgets/box.scm \
			gliver/contrib/ui/gleui/widgets/flex.scm \
			gliver/contrib/ui/gleui/widgets/align.scm \
			gliver/contrib/ui/gleui/widgets/stack.scm \
			gliver/contrib/ui/gleui/widgets/text.scm \
			gliver/contrib/ui/gleui/widgets/icon.scm \
			gliver/contrib/ui/gleui/widgets/grid.scm \
			gliver/contrib/ui/gleui/widgets/clickable.scm \
			gliver/contrib/ui/gleui/widgets/button.scm \
			gliver/contrib/ui/gleui/widgets.scm \
			gliver/contrib/ui/gleui/palette/state.scm \
			gliver/contrib/ui/gleui/palette/matching.scm \
			gliver/contrib/ui/gleui/palette/render.scm \
			gliver/contrib/ui/gleui/palette/input.scm \
			gliver/contrib/ui/gleui/palette.scm \
			gliver/contrib/ui/gleui/launcher.scm \
			gliver/contrib/ui/gleui/toast/state.scm \
			gliver/contrib/ui/gleui/toast/render.scm \
			gliver/contrib/ui/gleui/toast.scm \
			gliver/contrib/ui/gleui/notifications.scm \
			gliver/contrib/ui/gleui/statusbar/state.scm \
			gliver/contrib/ui/gleui/statusbar/worker.scm \
			gliver/contrib/ui/gleui/statusbar/render.scm \
			gliver/contrib/ui/gleui/statusbar/modules/workspaces.scm \
			gliver/contrib/ui/gleui/statusbar/modules/window.scm \
			gliver/contrib/ui/gleui/statusbar/modules/cpu.scm \
			gliver/contrib/ui/gleui/statusbar/modules/cpu-temp.scm \
			gliver/contrib/ui/gleui/statusbar/modules/ram.scm \
			gliver/contrib/ui/gleui/statusbar/modules/date.scm \
			gliver/contrib/ui/gleui/statusbar/modules/weather.scm \
			gliver/contrib/ui/gleui/statusbar/modules/battery.scm \
			gliver/contrib/ui/gleui/statusbar/modules/disk.scm \
			gliver/contrib/ui/gleui/statusbar/modules/keyboard.scm \
			gliver/contrib/ui/gleui/statusbar/modules/network.scm \
			gliver/contrib/ui/gleui/statusbar/modules/net-speed.scm \
			gliver/contrib/ui/gleui/statusbar/modules/mpd.scm \
			gliver/contrib/ui/gleui/statusbar/modules/volume.scm \
			gliver/contrib/ui/gleui/statusbar/modules/custom.scm \
			gliver/contrib/ui/gleui/statusbar.scm \
			gliver/contrib/ui/gleui.scm \
			gliver/contrib/ui/overlay/which-key.scm \
			gliver/contrib/ui/container/container-border.scm \
			gliver/contrib/ui/container/container-tab-indicator.scm \
			gliver/contrib/ui/wallpaper/wallpaper-basic.scm \
			gliver/contrib/windows/window-rules.scm \
			gliver/contrib/workspaces/workspace-group.scm \
			gliver/contrib/keybindings/stumpwm.scm \
			gliver/contrib/keybindings/sway.scm \
			gliver/contrib/keybindings/gliver.scm \
			gliver/contrib/integrations/pass.scm \
			gliver/contrib/layout/alternating.scm \
			gliver/contrib/layout/manual.scm

# phony and default make command
.PHONY: all compile test install uninstall clean gen check lint
all: compile

# compile scheme files into go in the provided directory
build/%.go: %.scm
	@echo "Compiling $<..."
	@mkdir -p $(dir $@)
	@guild compile -L . $(GUILD_ARGS) -o $@ $<

# prepare gliver/config.scm
# to support prefixed installations.
gliver/config.scm: gliver/config.scm.in
	sed -e "s|[@]GUILEDIR@|$(GUILEDIR)|" \
		-e "s|[@]GUILECCDIR@|$(GUILECCDIR)|" \
		-e "s|[@]PREFIX@|$(PREFIX)|" $< > $@

# build ffi.scm and include its dependencies
# gliver/deps/libxkbcommon.scm -> xkb
# gliver/wayland/client.scm -> libwayland-client
# gliver/deps/pango.scm -> pango, pangocairo, gobject
gliver/core/ffi.scm: gliver/core/ffi.scm.in
	sed -e "s|@LIBXKBCOMMON_LIBDIR@|$(LIBXKBCOMMON_LIBDIR)|" \
		-e "s|@LIBWAYLAND_CLIENT_LIBDIR@|$(LIBWAYLAND_CLIENT_LIBDIR)|" \
		-e "s|@LIBPANGO_LIBDIR@|$(LIBPANGO_LIBDIR)|" \
		-e "s|@LIBPANGOCAIRO_LIBDIR@|$(LIBPANGOCAIRO_LIBDIR)|" \
		-e "s|@LIBGOBJECT_LIBDIR@|$(LIBGOBJECT_LIBDIR)|" \
		-e "s|@LIBRSVG_LIBDIR@|$(LIBRSVG_LIBDIR)|" < $< > $@

# build each .scm file specified in modules into .go
# file in the build directory
COMPILED = $(patsubst %.scm, build/%.go, $(MODULES))
$(COMPILED): gliver/core/ffi.scm
compile: $(COMPILED)

# run automated test suites against headless river
test:
	@if [ -f tests/runner.scm ]; then \
		GUILE_AUTO_COMPILE=0 $(GUILE) -L . -C build tests/runner.scm; \
	fi

check: test

# auto-generate the river wayland protocol bindings
gen:
	$(GUILE) -L . tools/generate-bindings.scm \
		protocols/river-window-management-v1.xml \
		protocols/river-xkb-bindings-v1.xml \
		protocols/river-xkb-config-v1.xml \
		protocols/river-input-management-v1.xml \
		protocols/river-libinput-config-v1.xml \
		protocols/river-layer-shell-v1.xml \
        protocols/wayland.xml \
        protocols/wlr-layer-shell-unstable-v1.xml \
        protocols/xdg-shell.xml \
        protocols/fractional-scale-v1.xml \
        protocols/viewporter.xml \
		gliver/wayland/gen

install: compile
	@echo "Installing to $(PREFIX)..."
	install -Dm755 bin/gliver    $(DESTDIR)$(BINDIR)/gliver
	install -Dm755 bin/gliver-run  $(DESTDIR)$(BINDIR)/gliver-run
	install -Dm755 bin/gliver-repl $(DESTDIR)$(BINDIR)/gliver-repl

	# modules
	@for m in $(MODULES); do \
		install -Dm644 $$m $(DESTDIR)$(GUILEDIR)/$$m; \
	done

	# compiled modules
	@for g in $(COMPILED); do \
		if [ -f $$g ]; then \
			install -Dm644 $$g $(DESTDIR)$(GUILECCDIR)/$${g#build/}; \
		fi; \
	done

	# protocol files
	@for p in protocols/*.xml; do \
		install -Dm644 $$p \
			$(DESTDIR)$(PREFIX)/share/gliver/$$p; \
	done

	# example config
	install -Dm644 doc/examples/init.scm \
		$(DESTDIR)$(PREFIX)/share/gliver/examples/init.scm

	# wayland session desktop file
	install -Dm644 gliver.desktop \
		$(DESTDIR)$(SESSIONDIR)/gliver.desktop
	@echo "Done. You may need to add $(GUILEDIR) to GUILE_LOAD_PATH, as well\
as $(GUILECCDIR) to GUILE_LOAD_COMPILED_PATH."

uninstall:
	rm -f $(DESTDIR)$(BINDIR)/gliver
	rm -f $(DESTDIR)$(BINDIR)/gliver-repl
	rm -f $(DESTDIR)$(SESSIONDIR)/gliver.desktop
	rm -rf $(DESTDIR)$(GUILEDIR)/gliver
	rm -rf $(DESTDIR)$(GUILECCDIR)/gliver
	rm -rf $(DESTDIR)$(PREFIX)/share/gliver

clean:
	rm -rf build
	rm -f gliver/core/ffi.scm
	rm -rf "$${XDG_CACHE_HOME:-$$HOME/.cache}/guile/ccache/"*"$(CURDIR)"

run:
	cd $$HOME && \
	GLIVER_SOURCE_DIR="$(CURDIR)" \
	GLIVER_COMPILED_DIR="$(CURDIR)/build" \
	$(CURDIR)/bin/gliver

debug:
	cd $$HOME && \
	GLIVER_SOURCE_DIR="$(CURDIR)" \
	GLIVER_COMPILED_DIR="$(CURDIR)/build" \
	GUILE_AUTO_COMPILE=0 \
	$(CURDIR)/bin/gliver

repl:
	./bin/gliver-repl

pdf:
	emacs --batch -Q -l tools/export-pdf.el doc/manual.org

