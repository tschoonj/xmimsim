# Example custom detector response plug-ins (xmimsim --custom-detector-response)
detector_response1 = shared_module('detector-response1', 'detector-response1.F90',
  name_prefix: '',
  name_suffix: module_suffix,
  include_directories: [top_inc, inc],
  dependencies: [openmp_dep, xraylib_f03_dep, rng_dep],
  # linking also puts the libxmimsim Fortran modules on the include path
  link_with: libxmimsim,
  install_rpath: plugin_rpath,
  install: true,
  install_dir: plugindir,
)
detector_response2 = shared_module('detector-response2', 'detector-response2.c',
  name_prefix: '',
  name_suffix: module_suffix,
  include_directories: [top_inc, inc],
  dependencies: [openmp_dep, glib_dep, xml2_dep, xraylib_dep],
  link_with: libxmimsim,
  install_rpath: plugin_rpath,
  install: true,
  install_dir: plugindir,
)
