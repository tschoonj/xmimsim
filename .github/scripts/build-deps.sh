#!/bin/bash
# Build the dependencies of XMI-MSIM that distributions do not package:
# xraylib (with Fortran bindings), easyRNG and, with --gui, gtkmm-plplot 2.x
# (the GTK3 series). Used by the CI; also handy for a local setup.
#
#   build-deps.sh <prefix> [--gui]
set -euo pipefail

PREFIX=$1
GUI=${2:-}
XRAYLIB_REF=${XRAYLIB_REF:-master}
EASYRNG_REF=${EASYRNG_REF:-master}
GTKMM_PLPLOT_REF=${GTKMM_PLPLOT_REF:-gtkmm-plplot-2.5}

WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
export PKG_CONFIG_PATH="$PREFIX/lib/pkgconfig:$PREFIX/lib/$(uname -m)-linux-gnu/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"

build() {  # name repo ref [meson options...]
	local name=$1 repo=$2 ref=$3
	shift 3
	echo "::group::$name ($ref)"
	git clone --quiet --depth 1 --branch "$ref" "$repo" "$WORK/$name"
	meson setup "$WORK/$name/build" "$WORK/$name" --prefix="$PREFIX" --libdir=lib \
		--buildtype=release "$@"
	meson compile -C "$WORK/$name/build"
	meson install -C "$WORK/$name/build" --quiet
	echo "::endgroup::"
}

build xraylib https://github.com/tschoonj/xraylib.git "$XRAYLIB_REF" \
	-Dfortran-bindings=enabled -Dpython-bindings=disabled -Dpython-numpy-bindings=disabled
build easyRNG https://github.com/tschoonj/easyRNG.git "$EASYRNG_REF"
if [ "$GUI" = "--gui" ]; then
	build gtkmm-plplot https://github.com/tschoonj/gtkmm-plplot.git "$GTKMM_PLPLOT_REF" \
		-Dbuild-documentation=disabled
fi
