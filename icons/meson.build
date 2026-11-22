if gui_enabled
  install_data('com.github.tschoonj.xmimsim.gui.desktop',
               install_dir: datadir / 'applications')
  foreach size : ['16x16', '32x32', '64x64', '128x128', '256x256']
    install_data(
      size / 'Logo_xmi_msim.png',
      size / 'Logo_xmi_msim_red.png',
      size / 'Logo_xmi_msim_archive.png',
      size / 'Logo_xmi_msim_Gnome_XMSI.png',
      size / 'Logo_xmi_msim_Gnome_XMSO.png',
      size / 'Logo_xmi_msim_Gnome_XMSA.png',
      size / 'Radiation_warning_symbol.png',
      install_dir: datadir / 'icons' / 'hicolor' / size / 'apps',
    )
  endforeach
endif
