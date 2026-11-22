# Installed: tells users of the library which optional features it has
xmi_config_h = configure_file(
  output: 'xmi_config.h',
  configuration: xmi_cdata,
)

xmimsim_headers = files(
  'xmi_random.h',
  'xmi_data_structs.h',
  'xmi_xml.h',
  'xmi_main.h',
  'xmi_pymca.h',
  'xmi_solid_angle.h',
  'xmi_xslt.h',
  'xmi_detector.h',
  'xmi_data.h',
  'xmi_msim.h',
  'xmi_ebel.h',
  'xmi_aux.h',
  'xmi_xrmc.h',
  'xmi_error.h',
  'xmi_spline.h',
  'xmi_transmission_efficiency.h',
  'xmi_gobject.h',
  'xmi_job.h',
  'xmi_batch.h',
)
if ga_enabled
  xmimsim_headers += files('xmi_google_analytics.h')
endif
if os_windows
  xmimsim_headers += files('xmi_registry_win.h')
endif
if mac_integration
  xmimsim_headers += files('xmi_resources_mac.h')
endif

install_headers(xmimsim_headers, xmi_config_h, subdir: 'xmimsim')
