# Building XMI-MSIM with Meson

XMI-MSIM builds with [Meson](https://mesonbuild.com) (>= 0.60) and Ninja.

## Dependencies

Required: a C compiler and a Fortran 2003 compiler with OpenMP (gcc/gfortran,
or Homebrew LLVM clang with gfortran on macOS), pkg-config, glib/gio (>= 2.40),
libxml2, libxslt, HDF5, [xraylib](https://github.com/tschoonj/xraylib) with its
Fortran 2003 bindings (>= 4.0), and [easyRNG](https://github.com/tschoonj/easyRNG)
(built with Fortran support).

xraylib and easyRNG are rarely packaged; `.github/scripts/build-deps.sh <prefix>`
builds both from git into `<prefix>` (add `--gui` for gtkmm-plplot 2.5 too), as
the CI does. Then add `<prefix>/lib/pkgconfig` to `PKG_CONFIG_PATH`.

Optional: gtkmm-plplot-2.0 and libpeas-2 (GUI), gobject-introspection
(Python bindings), OpenCL, Metal (macOS), MPI, json-glib and libsoup-3.0 (update
checker; libsoup also lets the test suite download its data).

## Build, test, install

```sh
meson setup build --prefix="$HOME/xmimsim"
meson compile -C build
meson test -C build            # downloads test data; some tests take minutes
meson install -C build
```

Each configuration gets its own build directory, so several can coexist:

```sh
meson setup build-nogui -Dgui=disabled
meson setup build-debug --buildtype=debug
```

The test suite looks for its data files in `../xmimsim.wiki` next to the source
tree first (`git clone https://github.com/tschoonj/xmimsim.wiki.git`) and
downloads them otherwise.

### macOS (Homebrew)

```sh
brew install meson ninja pkg-config gcc llvm hdf5 glib libxml2 libxslt
BREW=$(brew --prefix)
export FC=gfortran CC=$BREW/opt/llvm/bin/clang CXX=$BREW/opt/llvm/bin/clang++ OBJC=$BREW/opt/llvm/bin/clang
export LDFLAGS="-L$BREW/opt/llvm/lib -Wl,-rpath,$BREW/opt/llvm/lib"
export PKG_CONFIG_PATH="/path/to/xraylib-and-easyRNG/lib/pkgconfig:$PKG_CONFIG_PATH"
meson setup build --prefix="$HOME/xmimsim"
```

Optional extras from Homebrew: `libsoup` (test data downloads), `json-glib` and
`libsoup` (update checker), `gobject-introspection` and `pygobject3` (Python
bindings), `gtk+3` and `libpeas` (GUI). The GUI also needs gtkmm-plplot-2.0,
which is not in Homebrew core.

## Options

| Option | Default | |
|---|---|---|
| `gui` | auto | GTK3 interface (gtkmm-plplot-2.0, libpeas-2) |
| `introspection` | auto | GObject introspection data (Python bindings) |
| `opencl` | auto | OpenCL solid angle plug-in |
| `metal` | auto | Metal solid angle plug-in (macOS) |
| `mpi` | disabled | MPI support in `xmimsim` |
| `custom-detector-response` | false | example detector response plug-ins |
| `updater` | disabled | GUI update checker (json-glib, libsoup-3.0) |
| `tests` | true | test suite |
| `mac-integration` | false | build for the macOS app bundle (GTK with Quartz backend) |

Set them with `-Dname=value` at setup, or later with `meson configure build -Dname=value`.

## Install locations

The install locations are compiled in, as with the former autotools build:
the interaction database, the XML catalog and DTD in `<prefix>/share/xmimsim`,
the GPU plug-ins in `<libdir>/xmimsim`, the GUI's X-ray source plug-ins in
`<libdir>/xmimsim-gui/sources`. On Windows they are read from the registry
written by the installer; with `-Dmac-integration=true` from the app bundle's
resources. Installed programs find `libxmimsim` through an rpath to `<libdir>`.

## After installing

Generate the interaction database once (takes several minutes):

```sh
$HOME/xmimsim/bin/xmimsim-db $HOME/xmimsim/share/xmimsim/xmimsimdata.h5
```
