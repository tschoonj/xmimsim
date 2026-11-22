if os_darwin
  # launchd job for xmimsim-harvester
  plist_data = configuration_data()
  plist_data.set('prefix', prefix)
  configure_file(
    input: 'be.ugent.xmi.harvester.plist.in',
    output: 'be.ugent.xmi.harvester.plist',
    configuration: plist_data,
    install_dir: 'Library' / 'LaunchDaemons',
  )
endif
