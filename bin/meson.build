bin_inc = include_directories('.')
src_and_bin_inc = [top_inc, inc, src_inc, bin_inc]
bin_c_args = strict_cflags

cli_deps = [libxmimsim_dep, glib_dep, gmodule_dep, xml2_dep, xraylib_dep]
if soup_dep.found()
  cli_deps += soup_dep.partial_dependency(compile_args: true)
endif

# ---------------------------------------------------------------------------
# Command line tools
# ---------------------------------------------------------------------------
# On Windows xmimsim runs without a console window (it is started by the
# GUI); xmimsim-cli is the console version.
xmimsim_exe = executable('xmimsim', 'xmimsim.c',
  include_directories: src_and_bin_inc,
  c_args: bin_c_args,
  dependencies: cli_deps + [openmp_dep, mpi_dep],
  win_subsystem: 'windows',
  install_rpath: bin_rpath,
  install: true,
)
if os_windows
  executable('xmimsim-cli', 'xmimsim.c',
    include_directories: src_and_bin_inc,
    c_args: bin_c_args,
    dependencies: cli_deps + [openmp_dep, mpi_dep],
    install: true,
  )
endif

simple_tools = {
  'xmimsim-db': 'xmimsim-db.c',
  'xmimsim-pymca': 'xmimsim-pymca.c',
  'xmimsim-conv': 'xmimsim-conv.c',
  'xmso2xmsi': 'xmso2xmsi.c',
  'xmso2spe': 'xmso2spe.c',
  'xmso2csv': 'xmso2csv.c',
  'xmso2htm': 'xmso2htm.c',
  'xmsi2xrmc': 'xmsi2xrmc.c',
  'xmsa2xmso': 'xmsa2xmso.c',
}
tool_exes = {}
foreach name, src : simple_tools
  tool_exes += {name: executable(name, src,
    include_directories: src_and_bin_inc,
    c_args: bin_c_args,
    dependencies: cli_deps + [openmp_dep],
    install_rpath: bin_rpath,
    install: true,
  )}
endforeach

if not os_windows
  executable('xmimsim-harvester', 'xmimsim-harvester.c',
    include_directories: src_and_bin_inc,
    c_args: bin_c_args,
    dependencies: cli_deps + [threads_dep],
    install_rpath: bin_rpath,
    install: true,
  )
endif

# ---------------------------------------------------------------------------
# GUI
# ---------------------------------------------------------------------------
if gui_enabled
  gui_headers = files(
    'xmimsim-gui.h',
    'xmimsim-gui-pp.h',
    'xmimsim-gui-prefs.h',
    'xmimsim-gui-source-abstract.h',
    'xmimsim-gui-compound-dialog.h',
    'xmimsim-gui-catalog-dialog.h',
    'xmimsim-gui-layer-dialog.h',
    'xmimsim-gui-type-builtins.h',
    'xmimsim-gui-utils.h',
    'xmimsim-gui-utils-pp.h',
    'xmimsim-gui-export-canvas-dialog.h',
    'xmimsim-gui-tools.h',
    'xmimsim-gui-sources-dialog.h',
    'xmimsim-gui-discrete-energy-dialog.h',
    'xmimsim-gui-continuous-energy-dialog.h',
    'xmimsim-gui-compat.h',
    'xmimsim-gui-colors.h',
    'xmimsim-gui-xmsi-selection-scrolled-window.h',
    'xmimsim-gui-options-box.h',
    'xmimsim-gui-xmsa-viewer-window.h',
    'xmimsim-gui-xmso-results-scrolled-window.h',
    'xmimsim-gui-undo-manager.h',
    'xmimsim-gui-energies-box.h',
    'xmimsim-gui-layer-box.h',
    'xmimsim-gui-clipboard-manager.h',
    'xmimsim-gui-long-task-window.h',
    'xmimsim-gui-controls-scrolled-window.h',
    'xmimsim-gui-xmsi-config-scrolled-window.h',
    'xmimsim-gui-application.h',
    'xmimsim-gui-application-window.h',
    'xmimsim-gui-xmso-results-application-window.h',
    'xmimsim-gui-batch-assistant.h',
    'xmimsim-gui-gobject.h',
    'xmimsim-gui-batch-archive-settings-box.h',
    'xmimsim-gui-plugins-engine.h',
    'xmimsim-gui-batch-controls-box.h',
    'xmimsim-gui-batch-multi-selection-type-grid.h',
  )

  gui_sources = files(
    'xmimsim-gui-options-box.c',
    'xmimsim-gui-prefs.c',
    'xmimsim-gui-source-abstract.c',
    'xmimsim-gui-colors.c',
    'xmimsim-gui-compound-dialog.c',
    'xmimsim-gui-catalog-dialog.c',
    'xmimsim-gui-layer-dialog.c',
    'xmimsim-gui-type-builtins.c',
    'xmimsim-gui-utils.c',
    'xmimsim-gui-utils-pp.cpp',
    'xmimsim-gui-export-canvas-dialog.cpp',
    'xmimsim-gui-tools.c',
    'xmimsim-gui-sources-dialog.cpp',
    'xmimsim-gui-discrete-energy-dialog.c',
    'xmimsim-gui-continuous-energy-dialog.c',
    'xmimsim-gui-xmsi-selection-scrolled-window.c',
    'xmimsim-gui-xmsa-viewer-window.cpp',
    'xmimsim-gui-xmso-results-scrolled-window.cpp',
    'xmimsim-gui-undo-manager.c',
    'xmimsim-gui-energies-box.c',
    'xmimsim-gui-layer-box.c',
    'xmimsim-gui-clipboard-manager.c',
    'xmimsim-gui-long-task-window.c',
    'xmimsim-gui-controls-scrolled-window.c',
    'xmimsim-gui-xmsi-config-scrolled-window.c',
    'xmimsim-gui-application.c',
    'xmimsim-gui-application-window.c',
    'xmimsim-gui-xmso-results-application-window.c',
    'xmimsim-gui-batch-assistant.c',
    'xmimsim-gui-gobject.c',
    'xmimsim-gui-batch-archive-settings-box.c',
    'xmimsim-gui-plugins-engine.c',
    'xmimsim-gui-batch-controls-box.c',
    'xmimsim-gui-batch-multi-selection-type-grid.c',
    'xmimsim-gui-source-tube-ebel.c',
    'xmimsim-gui-source-radionuclide.c',
  )
  gui_lib_deps = [libxmimsim_dep, gui_deps, xml2_dep, xraylib_dep, gmodule_dep]
  if updater_enabled
    gui_headers += files('xmimsim-gui-updater.h')
    gui_sources += files('xmimsim-gui-updater.c')
    gui_lib_deps += [json_glib_dep, soup_dep]
  endif
  if ga_enabled
    gui_lib_deps += soup_dep
  endif
  gui_link_args = []
  if os_darwin
    # Cocoa glue: menus, dock and file associations
    gui_sources += files('xmimsim-gui-osx.m')
    gui_lib_deps += dependency('appleframeworks', modules: ['Cocoa'])
  endif
  if mac_integration
    gui_link_args += ['-Wl,-headerpad_max_install_names']
  endif
  if os_windows
    gui_link_args += ['-Wl,--output-def,libxmimsim-gui-0.def', '-Wl,--export-all-symbols']
  endif

  gui_resources = gnome.compile_resources('xmimsim-gui-resources', 'xmimsim-gui.gresource.xml',
    c_name: 'xmi_msim_gui',
    export: true,
    source_dir: meson.current_source_dir(),
  )

  gui_c_args = bin_c_args + ['-DG_LOG_DOMAIN="XmiMsimGui"']
  libxmimsim_gui = shared_library('xmimsim-gui',
    gui_sources, gui_resources,
    include_directories: src_and_bin_inc,
    c_args: gui_c_args + windows_dll_c_args,
    cpp_args: ['-DG_LOG_DOMAIN="XmiMsimGui"'] + windows_dll_c_args,
    objc_args: ['-DG_LOG_DOMAIN="XmiMsimGui"'],
    link_args: gui_link_args,
    dependencies: gui_lib_deps,
    version: lib_version,
    soversion: lib_soversion,
    install_rpath: lib_rpath,
    install: true,
  )
  install_headers(gui_headers, subdir: 'xmimsim-gui')

  libxmimsim_gui_dep = declare_dependency(
    link_with: libxmimsim_gui,
    include_directories: bin_inc,
    dependencies: [libxmimsim_dep, gui_deps],
  )

  gui_exe_sources = files('xmimsim-gui-main.c')
  if os_windows
    windows = import('windows')
    gui_exe_sources += windows.compile_resources('xmimsim-icon.rc',
      args: [
        '-DXMIMSIM_WIN_ICO="@0@"'.format(meson.project_source_root() / 'icons' / 'Logo_xmi_msim_Win7.ico'),
        '-DXMIMSIM_WIN_ICO_XMSI="@0@"'.format(meson.project_source_root() / 'icons' / 'Logo_xmi_msim_Win7_XMSI.ico'),
        '-DXMIMSIM_WIN_ICO_XMSO="@0@"'.format(meson.project_source_root() / 'icons' / 'Logo_xmi_msim_Win7_XMSO.ico'),
        '-DXMIMSIM_WIN_ICO_XMSA="@0@"'.format(meson.project_source_root() / 'icons' / 'Logo_xmi_msim_Win7_XMSA.ico'),
      ])
  endif
  executable('xmimsim-gui', gui_exe_sources,
    include_directories: src_and_bin_inc,
    c_args: gui_c_args,
    dependencies: [libxmimsim_gui_dep, xml2_dep, xraylib_dep],
    win_subsystem: 'windows',
    install_rpath: bin_rpath,
    install: true,
  )

  # Example source plug-in, used during development only (not installed)
  shared_module('xmimsim-gui-source-random', 'xmimsim-gui-source-random.c',
    include_directories: src_and_bin_inc,
    c_args: gui_c_args,
    dependencies: [libxmimsim_gui_dep, xml2_dep, xraylib_dep, rng_dep],
    install: false,
  )

  if introspection_enabled
    gnome.generate_gir(libxmimsim_gui,
      sources: files(
        'xmimsim-gui-source-abstract.c',
        'xmimsim-gui-source-abstract.h',
        'xmimsim-gui-xmsa-viewer-window.cpp',
        'xmimsim-gui-xmsa-viewer-window.h',
        'xmimsim-gui-xmso-results-scrolled-window.cpp',
        'xmimsim-gui-xmso-results-scrolled-window.h',
        'xmimsim-gui-application.c',
        'xmimsim-gui-application.h',
        'xmimsim-gui-utils-pp.cpp',
        'xmimsim-gui-utils-pp.h',
        'xmimsim-gui-type-builtins.c',
        'xmimsim-gui-type-builtins.h',
        'xmimsim-gui-xmso-results-application-window.c',
        'xmimsim-gui-xmso-results-application-window.h',
        'xmimsim-gui-source-tube-ebel.h',
        'xmimsim-gui-source-tube-ebel.c',
        'xmimsim-gui-source-radionuclide.h',
        'xmimsim-gui-source-radionuclide.c',
      ),
      namespace: 'XmiMsimGui',
      nsversion: '1.0',
      includes: ['GObject-2.0', 'Gtk-3.0', xmimsim_gir[0]],
      header: 'xmimsim-gui.h',
      include_directories: src_and_bin_inc,
      extra_args: ['--warn-all'],
      install: true,
    )
  endif
endif
