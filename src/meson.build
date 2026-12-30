src_inc = include_directories('.')

xmi_resources = gnome.compile_resources('xmi_resources', 'xmi.gresource.xml',
  c_name: 'xmi',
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

libxmimsim_c_args = strict_cflags + windows_dll_c_args + [
  '-DG_LOG_DOMAIN="XmiMsim"',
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
if mac_integration
  libxmimsim_deps += dependency('appleframeworks', modules: ['Foundation', 'Security'])
endif
foreach d : gui_deps + (updater_enabled ? [json_glib_dep] : [])
  # xmi_aux.c reports the GTK, gtkmm-plplot and json-glib versions: headers only
  libxmimsim_deps += d.partial_dependency(compile_args: true, includes: true)
endforeach
if updater_enabled
  # xmi_soup_session_new(), used by the updater
  libxmimsim_deps += soup_dep
elif soup_dep.found()
  # xmi_aux.c reports the libsoup version: headers only
  libxmimsim_deps += soup_dep.partial_dependency(compile_args: true)
endif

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
  dependencies: [glib_dep, gobject_dep, xml2_dep, xraylib_dep] +
    # xmi_private.h includes libsoup/soup.h when the updater is built
    (updater_enabled ? [soup_dep.partial_dependency(compile_args: true)] : []),
)

# The Fortran modules are part of the API used by Fortran detector response
# plug-ins: install them next to the C headers.
xmimsim_fortran_modules = [
  'xmimsim_main', 'xmimsim_aux', 'xmimsim_solid_angle', 'xmimsim_data',
  'xmimsim_varred', 'xmimsim_detector', 'xmimsim_glib',
]
meson.add_install_script(find_program('install-fortran-modules.py'),
  libxmimsim.full_path(), includedir / 'xmimsim', xmimsim_fortran_modules)

# Plug-ins loaded at runtime through GModule (the custom detector response
# examples). G_MODULE_SUFFIX is "so" on every Unix, macOS included.
module_suffix = os_windows ? 'dll' : 'so'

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
