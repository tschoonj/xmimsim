src_inc = include_directories('.')

xmi_resources = gnome.compile_resources('xmi_resources', 'xmi.gresource.xml',
  c_name: 'xmi',
  export: true,  # xmi_get_resource() is also used by the GPU plug-ins
  source_dir: meson.current_source_dir(),
)

libxmimsim_sources = files(
  'xmi_xml.c',
  'xmi_data_structs.c',
  'xmi_aux.c',
  'xmi_glib_f.F90',
  'xmi_aux_f.F90',
  'xmi_data_f.F90',
  'xmi_data.c',
  'xmi_solid_angle_f.F90',
  'xmi_variance_reduction.F90',
  'xmi_detector_f.F90',
  'xmi_main.F90',
  'xmi_lines.c',
  'xmi_pymca.c',
  'xmi_solid_angle.c',
  'xmi_xslt.c',
  'xmi_detector.c',
  'xmi_ebel.F90',
  'xmi_xrmc.c',
  'xmi_spline.c',
  'xmi_transmission_efficiency.c',
  'xmi_gobject.c',
  'xmi_job.c',
  'xmi_type_builtins.c',
  'xmi_batch.c',
)
if os_windows
  libxmimsim_sources += files('xmi_random_win.c', 'xmi_registry_win.c', 'xmi_win32_inputstream.c')
else
  libxmimsim_sources += files('xmi_random.c', 'xmi_random_dev.c')
endif
if ga_enabled
  libxmimsim_sources += files('xmi_google_analytics.c')
endif

libxmimsim_c_args = strict_cflags + windows_dll_c_args + [
  '-DG_LOG_DOMAIN="XmiMsim"',
  '-DRANGE_DIVIDER=8',
]
libxmimsim_link_args = []
if os_windows
  libxmimsim_link_args += ['-Wl,--output-def,libxmimsim-0.def', '-Wl,--export-all-symbols']
endif
if mac_integration
  # the app bundle: data files are looked up in the bundle resources
  libxmimsim_sources += files('xmi_resources_mac.m')
  libxmimsim_link_args += ['-Wl,-headerpad_max_install_names']
endif

libxmimsim_deps = [
  hdf5_dep, threads_dep, xslt_dep, xml2_dep, glib_dep, gio_dep, gio_os_dep,
  gobject_dep, gmodule_dep, xraylib_dep, xraylib_f03_dep, rng_dep, openmp_dep,
  m_dep, dl_dep,
]
if ga_enabled or updater_enabled
  # Google Analytics and xmi_soup_session_new() (updater)
  libxmimsim_deps += soup_dep
elif soup_dep.found()
  # xmi_aux.c reports the libsoup version: headers only
  libxmimsim_deps += soup_dep.partial_dependency(compile_args: true)
endif
if mac_integration
  libxmimsim_deps += dependency('appleframeworks', modules: ['Foundation'])
endif
foreach d : gui_deps + (updater_enabled ? [json_glib_dep] : [])
  # xmi_aux.c reports the GTK, gtkmm-plplot and json-glib versions: headers only
  libxmimsim_deps += d.partial_dependency(compile_args: true)
endforeach

libxmimsim = shared_library('xmimsim',
  libxmimsim_sources, xmi_resources,
  include_directories: [top_inc, inc],
  c_args: libxmimsim_c_args,
  objc_args: ['-DG_LOG_DOMAIN="XmiMsim"'],
  link_args: libxmimsim_link_args,
  dependencies: libxmimsim_deps,
  version: lib_version,
  soversion: lib_soversion,
  install_rpath: lib_rpath,
  install: true,
)

libxmimsim_dep = declare_dependency(
  link_with: libxmimsim,
  include_directories: inc,
  dependencies: [glib_dep, gobject_dep, xml2_dep, xraylib_dep],
)

# The Fortran modules are part of the API used by Fortran detector response
# plug-ins: install them next to the C headers.
xmimsim_fortran_modules = [
  'xmimsim_main', 'xmimsim_aux', 'xmimsim_solid_angle', 'xmimsim_data',
  'xmimsim_varred', 'xmimsim_detector', 'xmimsim_glib',
]
meson.add_install_script(find_program('install-fortran-modules.py'),
  libxmimsim.full_path(), includedir / 'xmimsim', xmimsim_fortran_modules)

# ---------------------------------------------------------------------------
# GPU solid angle plug-ins, loaded at runtime through GModule.
# G_MODULE_SUFFIX is "so" on every Unix, macOS included.
# ---------------------------------------------------------------------------
module_suffix = os_windows ? 'dll' : 'so'

if opencl_dep.found()
  xmimsim_cl = shared_module('xmimsim-cl',
    # xmi_resources[1] is the generated header: listing it makes ninja
    # generate it before compiling the plug-in
    'xmi_solid_angle_cl.c', xmi_resources[1],
    name_prefix: '',
    name_suffix: module_suffix,
    include_directories: [top_inc, inc],
    c_args: strict_cflags + ['-DG_LOG_DOMAIN="XmiMsim"', '-DRANGE_DIVIDER=8'],
    dependencies: [opencl_dep, glib_dep, gmodule_dep, gio_dep, xraylib_dep, xml2_dep],
    link_with: libxmimsim,
    install_rpath: plugin_rpath,
    install: true,
    install_dir: plugindir,
  )
endif

if metal_dep.found()
  xmimsim_metal = shared_module('xmimsim-metal',
    'xmi_solid_angle_metal.m', xmi_resources[1],
    name_prefix: '',
    name_suffix: module_suffix,
    include_directories: [top_inc, inc],
    objc_args: ['-DG_LOG_DOMAIN="XmiMsim"', '-DRANGE_DIVIDER=8'],
    dependencies: [metal_dep, glib_dep, gmodule_dep, gio_dep, xraylib_dep, xml2_dep],
    link_with: libxmimsim,
    install_rpath: plugin_rpath,
    install: true,
    install_dir: plugindir,
  )
  metal_air = custom_target('xmi_kernels.air',
    input: 'xmi_kernels.metal',
    output: 'xmi_kernels.air',
    command: [xcrun, '--sdk', 'macosx', 'metal', '-DRANGE_DIVIDER=8',
              '-I' + meson.current_source_dir(), '-c', '@INPUT@', '-o', '@OUTPUT@'],
  )
  custom_target('xmi_kernels.metallib',
    input: metal_air,
    output: 'xmi_kernels.metallib',
    command: [xcrun, '--sdk', 'macosx', 'metallib', '@INPUT@', '-o', '@OUTPUT@'],
    install: true,
    install_dir: pkgdatadir,
    build_by_default: true,
  )
endif

# ---------------------------------------------------------------------------
# GObject introspection
# ---------------------------------------------------------------------------
introspection_enabled = false
gir_dep = dependency('gobject-introspection-1.0', version: '>= 1.46.0',
                     required: get_option('introspection'))
if gir_dep.found() and get_option('default_library') != 'static'
  introspection_enabled = true
  python3 = find_program('python3')
  introspection_sources = files(
    '../include/xmi_data_structs.h',
    '../include/xmi_job.h',
    '../include/xmi_gobject.h',
    'xmi_type_builtins.h',
    'xmi_private.h',
    '../include/xmi_xml.h',
    '../include/xmi_error.h',
    '../include/xmi_aux.h',
    '../include/xmi_data.h',
    '../include/xmi_batch.h',
    'xmi_data_structs.c',
    'xmi_job.c',
    'xmi_gobject.c',
    'xmi_type_builtins.c',
    'xmi_xml.c',
    'xmi_aux.c',
    'xmi_batch.c',
  )
  if ga_enabled
    introspection_sources += files('../include/xmi_google_analytics.h', 'xmi_google_analytics.c')
  endif
  xmimsim_gir = gnome.generate_gir(libxmimsim,
    sources: introspection_sources,
    namespace: 'XmiMsim',
    nsversion: '1.0',
    includes: ['GObject-2.0', 'libxml2-2.0'],
    header: 'xmi_gobject.h',
    dependencies: [xraylib_dep],
    include_directories: [top_inc, inc],
    extra_args: [
      '--warn-all',
      '--accept-unprefixed',
      '--c-include=xmi_data_structs.h',
      '--identifier-filter-cmd=@0@ @1@'.format(python3.full_path(), meson.current_source_dir() / 'identfilter.py'),
      '--symbol-filter-cmd=@0@ @1@'.format(python3.full_path(), meson.current_source_dir() / 'symbolfilter.py'),
    ],
    install: true,
  )
endif
