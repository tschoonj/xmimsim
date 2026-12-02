#!/bin/bash
# Turn a Meson installation of XMI-MSIM into a self-contained tree for the
# Windows installer: the DLLs of MSYS2 and of the extra dependencies go next
# to the executables, together with the runtime data of GTK, PLplot,
# gobject-introspection and Python (for the GUI plug-ins).
#
# Run in an MSYS2 UCRT64 shell after `meson install`:
#
#   windows/make-bundle.sh <install prefix> <deps prefix> <xmimsimdata.h5>
#
# The resulting layout under the prefix is what windows/xmimsim.iss packs and
# what the registry keys written by the installer point to:
#
#   bin\                       executables and all DLLs
#   lib\xmimsim\               OpenCL plug-in               (opencllib key)
#   lib\xmimsim-gui\sources\   X-ray source plug-ins        (sources key)
#   lib\girepository-1.0\      typelibs
#   share\xmimsim\             DTD, catalog, data file      (share, data keys)
#   share\plplot\              PLplot data (PLPLOT_LIB)
set -euo pipefail

PREFIX=$(cd "$1" && pwd)
DEPS=$(cd "$2" && pwd)
DATA=$3
MINGW=${MINGW_PREFIX:-/ucrt64}

say() { echo "--- $*"; }

# --- the database ------------------------------------------------------------
say "data file"
cp "$DATA" "$PREFIX/share/xmimsim/xmimsimdata.h5"

GUI=no
[ -f "$PREFIX/bin/xmimsim-gui.exe" ] && GUI=yes

# --- GTK, PLplot, Python runtime data ------------------------------------------
if [ $GUI = yes ]; then
	say "GTK runtime data"
	# GLib, GTK and gdk-pixbuf find these relative to the parent of bin\
	mkdir -p "$PREFIX/lib" "$PREFIX/share/glib-2.0/schemas" "$PREFIX/share/icons" "$PREFIX/etc"
	cp -r "$MINGW/lib/gdk-pixbuf-2.0" "$PREFIX/lib/"
	cp "$MINGW"/share/glib-2.0/schemas/org.gtk.Settings.*.xml "$PREFIX/share/glib-2.0/schemas/"
	glib-compile-schemas "$PREFIX/share/glib-2.0/schemas"
	cp -r "$MINGW/share/icons/Adwaita" "$PREFIX/share/icons/"
	mkdir -p "$PREFIX/share/icons/hicolor"
	cp "$MINGW/share/icons/hicolor/index.theme" "$PREFIX/share/icons/hicolor/"
	gtk-update-icon-cache-3.0 -q -f -t "$PREFIX/share/icons/hicolor" 2>/dev/null ||
		gtk-update-icon-cache -q -f -t "$PREFIX/share/icons/hicolor"
	mkdir -p "$PREFIX/etc/gtk-3.0"
	cat > "$PREFIX/etc/gtk-3.0/settings.ini" <<-EOF
		[Settings]
		gtk-font-name = Segoe UI 9
	EOF
	# TLS for the updater: GIO modules next to libgio, and the CA bundle
	# where xmi_soup_session_new() looks for it
	mkdir -p "$PREFIX/lib/gio/modules" "$PREFIX/GTK/ssl/certs"
	cp "$MINGW"/lib/gio/modules/*.dll "$PREFIX/lib/gio/modules/"
	cp "$MINGW/etc/ssl/certs/ca-bundle.crt" "$PREFIX/GTK/ssl/certs/"
	# g_spawn/GSubprocess (used to run simulations) need these helpers
	cp "$MINGW"/bin/gspawn-win64-helper*.exe "$PREFIX/bin/"

	say "PLplot data and drivers"
	PLPLOT_DATA=$(ls -d "$MINGW"/share/plplot* | head -n1)
	mkdir -p "$PREFIX/share/plplot"
	cp -r "$PLPLOT_DATA"/. "$PREFIX/share/plplot/"
	# dynamically loaded drivers, when PLplot was built with them
	PLPLOT_DRV=$(ls -d "$MINGW"/lib/plplot*/drivers 2>/dev/null | head -n1 || true)
	if [ -n "$PLPLOT_DRV" ]; then
		mkdir -p "$PREFIX/lib/plplot/drivers"
		cp -r "$PLPLOT_DRV"/. "$PREFIX/lib/plplot/drivers/"
	fi

	say "introspection data"
	mkdir -p "$PREFIX/lib/girepository-1.0"
	cp "$MINGW"/lib/girepository-1.0/*.typelib "$PREFIX/lib/girepository-1.0/"

	say "libpeas loaders and Python"
	if [ -d "$MINGW/lib/libpeas-2/loaders" ]; then
		mkdir -p "$PREFIX/lib/libpeas-2"
		cp -r "$MINGW/lib/libpeas-2/loaders" "$PREFIX/lib/libpeas-2/"
	else
		echo "warning: no libpeas-2 loaders in $MINGW/lib/libpeas-2"
	fi
	PYLIB=$(ls -d "$MINGW"/lib/python3.* | head -n1)
	PYVER=${PYLIB##*/}
	mkdir -p "$PREFIX/lib/$PYVER"
	# the standard library without what a GUI plug-in never needs
	tar -C "$PYLIB" -cf - \
		--exclude=test --exclude=tests --exclude=idlelib --exclude=tkinter \
		--exclude=turtledemo --exclude=ensurepip --exclude=lib2to3 \
		--exclude=__pycache__ --exclude=site-packages . |
		tar -C "$PREFIX/lib/$PYVER" -xf -
	mkdir -p "$PREFIX/lib/$PYVER/site-packages"
	for pkg in gi cairo; do
		[ -d "$PYLIB/site-packages/$pkg" ] &&
			cp -r "$PYLIB/site-packages/$pkg" "$PREFIX/lib/$PYVER/site-packages/"
	done
	find "$PREFIX/lib/$PYVER" -name __pycache__ -prune -exec rm -rf {} +
fi

# --- DLLs --------------------------------------------------------------------
# Collect every DLL that the executables and plug-in modules need from MSYS2
# or the dependency prefix, repeating until nothing new turns up.
say "DLLs"
cp "$DEPS"/bin/*.dll "$PREFIX/bin/"

modules() {
	find "$PREFIX" \( -name '*.exe' -o -name '*.dll' -o -name '*.pyd' \) -type f
}
# ntldd reads the import tables and prints "name => C:\path\name (0x...)".
# It only looks at its first argument: one call per module.
imports() {
	modules | xargs -d '\n' -n 1 ntldd 2>/dev/null | awk '$2 == "=>" { print $1, $3 }'
}
MINGW_W=$(cygpath -m "$MINGW/bin" | tr 'A-Z' 'a-z')
DEPS_W=$(cygpath -m "$DEPS/bin" | tr 'A-Z' 'a-z')
while :; do
	new=0
	while read -r name path; do
		path=$(cygpath -m "$path")
		dir=$(echo "${path%/*}" | tr 'A-Z' 'a-z')
		if [ "$dir" = "$MINGW_W" ] || [ "$dir" = "$DEPS_W" ]; then
			if [ ! -e "$PREFIX/bin/$name" ]; then
				cp "$path" "$PREFIX/bin/"
				new=1
			fi
		fi
	done < <(imports | sort -u)
	[ $new = 0 ] && break
done

# OpenCL: the ICD loader comes with the GPU drivers, never ship it
rm -f "$PREFIX/bin/OpenCL.dll"

say "check: every imported DLL is in the bundle or part of Windows"
names=$(imports | awk '{ print $1 }' | sort -uf)
# guard against a check that saw nothing
echo "$names" | grep -qix 'libxmimsim-0.dll' || { echo "ntldd output looks wrong"; exit 1; }
missing=$(echo "$names" |
	while read -r name; do
		case ${name,,} in api-ms-*|ext-ms-*|opencl.dll) continue ;; esac
		[ -e "$PREFIX/bin/$name" ] || [ -e "/c/Windows/System32/$name" ] || echo "$name"
	done)
if [ -n "$missing" ]; then
	echo "missing DLLs: $missing"
	exit 1
fi

du -sh "$PREFIX"
