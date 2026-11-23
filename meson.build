project('xmimsim', ['c', 'fortran'],
  version: '8.1',
  license: 'GPL-3.0-or-later',
  meson_version: '>= 0.60.0',
  default_options: [
    'buildtype=debugoptimized',
    'warning_level=1',
    'c_std=gnu11',
    'cpp_std=gnu++11',
  ],
)

version = meson.project_version()
version_parts = version.split('.')
# same shared library names as the former libtool build (-version-info 0:0:0)
lib_version = '0.0.0'
lib_soversion = '0'

cc = meson.get_compiler('c')
fc = meson.get_compiler('fortran')
gnome = import('gnome')
pkgconfig = import('pkgconfig')

host_system = host_machine.system()
os_windows = host_system == 'windows'
os_darwin = host_system == 'darwin'

prefix = get_option('prefix')
bindir = get_option('bindir')
libdir = get_option('libdir')
datadir = get_option('datadir')
includedir = get_option('includedir')
pkgdatadir = datadir / 'xmimsim'
plugindir = libdir / 'xmimsim'
gui_sources_dir = libdir / 'xmimsim-gui' / 'sources'

# Install locations compiled into the code. On Windows the registry, and in
# the macOS app bundle the bundle resources, are used instead.
cdata_paths = {
  'XMI_CATALOG': prefix / pkgdatadir / 'xmimsim_cat.xml',
  'XMIMSIM_HDF5_DEFAULT': prefix / pkgdatadir / 'xmimsimdata.h5',
  'XMI_OPENCL_LIB': prefix / plugindir,
  'XMI_METAL_LIB': prefix / plugindir,
  'XMI_METAL_KERNEL': prefix / pkgdatadir / 'xmi_kernels.metallib',
  'XMIMSIM_SOURCES_DEFAULT': prefix / gui_sources_dir,
  'XMIMSIM_TYPELIB_DEFAULT': prefix / libdir / 'girepository-1.0',
}

top_inc = include_directories('.')
inc = include_directories('include')

cdata = configuration_data()
xmi_cdata = configuration_data()

cdata.set_quoted('PACKAGE', meson.project_name())
cdata.set_quoted('PACKAGE_NAME', meson.project_name())
cdata.set_quoted('PACKAGE_VERSION', version)
cdata.set_quoted('PACKAGE_STRING', '@0@ @1@'.format(meson.project_name(), version))
cdata.set_quoted('PACKAGE_TARNAME', meson.project_name())
cdata.set_quoted('PACKAGE_BUGREPORT', 'https://github.com/tschoonj/xmimsim/issues')
cdata.set_quoted('PACKAGE_URL', 'https://github.com/tschoonj/xmimsim')
cdata.set_quoted('VERSION', version)
cdata.set('_GNU_SOURCE', 1)
foreach name, path : cdata_paths
  cdata.set_quoted(name, path)
endforeach

# Every HAVE_X has an XMI_MSIM_HAVE_X twin in the installed xmi_config.h
have = {}
foreach name : ['EASYRNG', 'FGSL10', 'FGSL11', 'LIBSOUP', 'GUI', 'JSONGLIB',
                'GOOGLE_ANALYTICS', 'OPENMPI', 'METAL', 'OPENCL']
  have += {name: false}
endforeach

# ---------------------------------------------------------------------------
# Required dependencies
# ---------------------------------------------------------------------------
xraylib_dep = dependency('libxrl', version: '>= 3.99.0')
xraylib_f03_dep = dependency('libxrlf03', version: '>= 3.99.0')
xml2_dep = dependency('libxml-2.0', version: '>= 2.9.1')
xslt_dep = dependency('libxslt', version: '>= 1.1.26')
glib_dep = dependency('glib-2.0', version: '>= 2.40.0')
gio_dep = dependency('gio-2.0', version: '>= 2.40.0')
gio_os_dep = dependency(os_windows ? 'gio-windows-2.0' : 'gio-unix-2.0', version: '>= 2.40.0')
gobject_dep = dependency('gobject-2.0', version: '>= 2.40.0')
gmodule_dep = dependency('gmodule-2.0')
hdf5_dep = dependency('hdf5', language: 'c')
threads_dep = dependency('threads')
openmp_dep = dependency('openmp')
m_dep = cc.find_library('m', required: false)
dl_dep = cc.find_library('dl', required: false)

foreach h : ['stdio.h', 'errno.h', 'fcntl.h', 'signal.h', 'stdlib.h', 'string.h',
             'locale.h', 'sys/stat.h', 'sys/types.h', 'time.h', 'stddef.h',
             'math.h', 'search.h']
  if not cc.has_header(h)
    error('Required header @0@ not found'.format(h))
  endif
endforeach
if not os_windows
  foreach h : ['sys/resource.h', 'syslog.h', 'unistd.h', 'dlfcn.h']
    if not cc.has_header(h)
      error('Required header @0@ not found'.format(h))
    endif
  endforeach
  cdata.set('HAVE_DLFCN_H', 1)
else
  if cc.has_function('rand_s', prefix: '#define _CRT_RAND_S\n#include <stdlib.h>')
    cdata.set('HAVE_RAND_S', 1)
  endif
endif

# Random number generator used by the Fortran code
rng_dep = dependency('', required: false)
rng_choice = get_option('rng')
if rng_choice in ['auto', 'easyRNG']
  easyrng = dependency('easyRNG', version: '>= 1.1', required: rng_choice == 'easyRNG')
  if easyrng.found() and easyrng.get_variable(pkgconfig: 'with_fortran', default_value: 'no') == 'yes'
    rng_dep = easyrng
    have += {'EASYRNG': true}
    cdata.set('EASYRNG_VERSION', easyrng.version())
    rng_pc = 'easyRNG >= 1.1'
    rng_name = 'easyRNG'
  elif rng_choice == 'easyRNG'
    error('easyRNG was built without Fortran bindings')
  endif
endif
if not have['EASYRNG']
  fgsl = dependency('fgsl', version: '>= 1.0.0', required: true)
  rng_dep = fgsl
  if fgsl.version().version_compare('>= 1.1.0')
    have += {'FGSL11': true}
    rng_pc = 'fgsl >= 1.1.0'
  else
    have += {'FGSL10': true}
    rng_pc = 'fgsl = 1.0.0'
  endif
  cdata.set('FGSL_VERSION', fgsl.version())
  rng_name = 'fgsl'
endif

# ---------------------------------------------------------------------------
# Optional dependencies
# ---------------------------------------------------------------------------
soup_dep = dependency('libsoup-2.4', version: '>= 2.42.0', required: false)
have += {'LIBSOUP': soup_dep.found()}

gui_deps = []
gui_enabled = false
if not get_option('gui').disabled()
  add_languages('cpp', required: get_option('gui'))
  gtkmm_plplot_dep = dependency('gtkmm-plplot-2.0', version: '>= 2.4', required: get_option('gui'))
  peas_dep = dependency('libpeas-1.0', version: '>= 1.22.0', required: get_option('gui'))
  gtk_dep = dependency('gtk+-3.0', required: get_option('gui'))
  if gtkmm_plplot_dep.found() and peas_dep.found() and gtk_dep.found()
    gui_enabled = true
    gui_deps = [gtkmm_plplot_dep, peas_dep, gtk_dep]
    if os_darwin
      add_languages('objc', required: true)
    endif
  endif
endif
have += {'GUI': gui_enabled}

mac_integration = false
if get_option('mac-integration')
  if not os_darwin
    error('mac-integration is only available on macOS')
  endif
  if not gui_enabled or not dependency('gtk+-quartz-3.0', required: false).found()
    error('mac-integration needs the GUI and GTK with the Quartz backend')
  endif
  mac_integration = true
  cdata.set('MAC_INTEGRATION', '')
  xmi_cdata.set('XMI_MSIM_MAC_INTEGRATION', '')
  add_languages('objc', required: true, native: false)
endif

updater_enabled = false
json_glib_dep = dependency('', required: false)
if gui_enabled and not get_option('updater').disabled()
  json_glib_dep = dependency('json-glib-1.0', version: '>= 0.8', required: get_option('updater'))
  if json_glib_dep.found() and soup_dep.found()
    updater_enabled = true
  elif get_option('updater').enabled()
    error('The updater needs json-glib-1.0 and libsoup-2.4')
  endif
endif
have += {'JSONGLIB': updater_enabled}

ga_enabled = false
if not get_option('google-analytics').disabled()
  if soup_dep.found() and gobject_dep.version().version_compare('>= 2.52.0')
    ga_enabled = true
  elif get_option('google-analytics').enabled()
    error('Google Analytics support needs libsoup-2.4 and gobject-2.0 >= 2.52.0')
  endif
endif
have += {'GOOGLE_ANALYTICS': ga_enabled}

mpi_dep = dependency('mpi', language: 'c', required: get_option('mpi'))
have += {'OPENMPI': mpi_dep.found()}

opencl_dep = dependency('OpenCL', required: get_option('opencl'))
if opencl_dep.found()
  if cc.has_header('OpenCL/cl.h', dependencies: opencl_dep)
    cdata.set('HAVE_OPENCL_CL_H', 1)
  elif cc.has_header('CL/cl.h', dependencies: opencl_dep)
    cdata.set('HAVE_CL_CL_H', 1)
  else
    opencl_dep = dependency('', required: false)
  endif
endif
have += {'OPENCL': opencl_dep.found()}

metal_dep = dependency('', required: false)
if os_darwin and not get_option('metal').disabled()
  add_languages('objc', required: get_option('metal'))
  metal_dep = dependency('appleframeworks', modules: ['Metal', 'Foundation'],
                         required: get_option('metal'))
  xcrun = find_program('xcrun', required: get_option('metal'))
  if not xcrun.found()
    metal_dep = dependency('', required: false)
  endif
elif get_option('metal').enabled()
  error('Metal is only available on macOS')
endif
have += {'METAL': metal_dep.found()}

foreach name, value : have
  if value
    cdata.set('HAVE_' + name, '')
    xmi_cdata.set('XMI_MSIM_HAVE_' + name, '')
  endif
endforeach

# ---------------------------------------------------------------------------
# Compiler flags
# ---------------------------------------------------------------------------
strict_cflags = cc.get_supported_arguments([
  '-Werror=missing-declarations',
  '-Werror=implicit-function-declaration',
  '-Werror=missing-prototypes',
  '-Werror=implicit',
  '-Werror=shadow',
  '-Werror=parentheses',
])
add_project_arguments(cc.get_supported_arguments(['-Wno-deprecated-declarations']), language: 'c')
add_project_arguments(fc.get_supported_arguments(['-ffree-line-length-none']), language: 'fortran')
# config.h is #included by the preprocessed Fortran sources as well
add_project_arguments('-DHAVE_CONFIG_H', language: ['c', 'fortran'])

# ---------------------------------------------------------------------------
# rpaths: like libtool, installed programs and plug-ins find libxmimsim in
# libdir. Not needed on Windows (DLLs next to the executables).
# ---------------------------------------------------------------------------
bin_rpath = os_windows ? '' : prefix / libdir
lib_rpath = bin_rpath
plugin_rpath = bin_rpath

# Windows: the DllMain hooks are compiled when DLL_EXPORT is defined, as
# libtool did for objects of a DLL; .def files are used by the installer.
windows_dll_c_args = os_windows ? ['-DDLL_EXPORT'] : []

subdir('include')
subdir('xml')
subdir('src')
subdir('bin')
subdir('etc')
subdir('icons')
subdir('examples')
if get_option('custom-detector-response')
  subdir('custom-detector-response')
endif
if get_option('tests')
  subdir('tests')
endif

configure_file(output: 'config.h', configuration: cdata)

# ---------------------------------------------------------------------------
# pkg-config files
# ---------------------------------------------------------------------------
pc_requires_private = ['libxrlf03 >= 3.99.0', 'libxslt >= 1.1.26', 'gio-2.0', rng_pc]
if ga_enabled
  pc_requires_private += ['libsoup-2.4 >= 2.42.0']
endif
pkgconfig.generate(
  name: 'xmimsim',
  filebase: 'libxmimsim',
  description: 'XMI-MSIM is a tool designed for the prediction of the spectral response of ED-XRF spectrometers through Monte Carlo simulations',
  version: version,
  libraries: '-L${libdir} -lxmimsim',
  requires: ['libxml-2.0 >= 2.9.1', 'libxrl >= 3.99.0', 'glib-2.0', 'gobject-2.0'],
  requires_private: pc_requires_private,
  subdirs: 'xmimsim',
  variables: ['rng=' + rng_name],
)

if gui_enabled
  pkgconfig.generate(
    name: 'xmimsim-gui',
    filebase: 'libxmimsim-gui',
    description: 'XMI-MSIM GTK widgets used by the graphical user interface',
    version: version,
    libraries: '-L${libdir} -lxmimsim-gui -lxmimsim',
    requires: ['libxmimsim = ' + version, 'gtkmm-plplot-2.0 >= 2.4', 'libpeas-1.0 >= 1.22.0'],
    requires_private: updater_enabled ? ['json-glib-1.0 >= 0.8', 'libsoup-2.4 >= 2.42.0'] : [],
    subdirs: 'xmimsim-gui',
  )
endif

summary({
  'prefix': prefix,
}, section: 'Directories')
summary({
  'Fortran RNG': rng_name,
  'GUI': gui_enabled,
  'updater': updater_enabled,
  'Google Analytics': ga_enabled,
  'MPI': mpi_dep.found(),
  'OpenCL': opencl_dep.found(),
  'Metal': metal_dep.found(),
  'macOS app bundle integration': mac_integration,
  'custom detector response plug-ins': get_option('custom-detector-response'),
  'introspection': introspection_enabled,
  'tests': get_option('tests'),
}, section: 'Features', bool_yn: true)
