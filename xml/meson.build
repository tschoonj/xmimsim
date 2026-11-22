install_data('xmimsim-1.0.dtd', install_dir: pkgdatadir)

# XML catalog that maps the DTD's URL to the installed copy (the catalog
# xmlcatalog generated in the autotools build). Not used on Windows (the
# registry gives the location) nor in the macOS app bundle.
xml_catalog_conf = configuration_data()
xml_catalog_conf.set('XMIMSIM_DATADIR', prefix / pkgdatadir)
configure_file(
  input: 'xmimsim_cat.xml.in',
  output: 'xmimsim_cat.xml',
  configuration: xml_catalog_conf,
  install: true,
  install_dir: pkgdatadir,
)
