if not soup_dep.found()
  error('The test suite needs libsoup-2.4 to download its data files: install it or configure with -Dtests=false')
endif

test_inc = [top_inc, inc, include_directories('.', '../src')]
test_c_args = ['-DABS_TOP_SRCDIR="@0@"'.format(meson.project_source_root())]

libxmimsim_test = static_library('xmimsim-test', 'libxmimsim-test.c',
  include_directories: test_inc,
  c_args: test_c_args,
  dependencies: [libxmimsim_dep, soup_dep, glib_dep, xml2_dep, xraylib_dep],
)
libxmimsim_test_dep = declare_dependency(
  link_with: libxmimsim_test,
  include_directories: test_inc,
  dependencies: [libxmimsim_dep, soup_dep, glib_dep, gio_dep, xml2_dep, xslt_dep, xraylib_dep],
)

test_env = environment()
test_env.set('ABS_TOP_SRCDIR', meson.project_source_root())
test_env.set('HDF5_DATA_DIR', meson.current_build_dir())
test_env.set('XMIMSIM_EXEC', xmimsim_exe.full_path())
test_env.set('XMIMSIM_NON_EXISTENT_EXEC', xmimsim_exe.full_path() + '-bad')
foreach name : ['xmso2csv', 'xmso2spe', 'xmsa2xmso', 'xmso2htm', 'xmso2xmsi']
  test_env.set(name.to_upper() + '_EXEC', tool_exes[name].full_path())
endforeach
# keep the tests away from anything installed on the system
test_env.set('XMI_CATALOG_PATH', meson.project_source_root() / 'xml' + '/')
test_env.set('XMIMSIM_USE_SYSTEM_CA_FILE', '1')
test_env.set('GI_TYPELIB_PATH', meson.project_build_root() / 'src')
test_env.set('LD_LIBRARY_PATH', meson.project_build_root() / 'src')
test_env.set('DYLD_LIBRARY_PATH', meson.project_build_root() / 'src')
test_env.prepend('PATH', meson.project_build_root() / 'src')

tests = {
  'test-read-xmsi': {},
  'test-read-xmso': {},
  'test-read-xmsa': {},
  'test-write-xmsi': {},
  'test-write-xmso': {},
  'test-write-xmsa': {},
  'test-xmso2csv': {'depends': [tool_exes['xmso2csv']]},
  'test-xmso2htm': {'depends': [tool_exes['xmso2htm']]},
  'test-xmso2spe': {'depends': [tool_exes['xmso2spe']]},
  'test-xmso2xmsi': {'depends': [tool_exes['xmso2xmsi']]},
  'test-xmsa2xmso': {'depends': [tool_exes['xmsa2xmso']], 'timeout': 1800},
  'test-pile-up': {'c_args': [
    '-DSRM1155_XMSO="@0@"'.format(meson.project_source_root() / 'examples' / 'srm1155.xmso'),
    '-DSRM1155_XMSI="@0@"'.format(meson.project_source_root() / 'examples' / 'srm1155.xmsi'),
  ]},
  'test-xmimsim-main-CaSO4': {},
  'test-version': {},
  'test-cubic-spline': {},
  'test-ebel': {'c_args': [
    '-DTRANSMISSION_FILE="@0@"'.format(meson.current_source_dir() / 'transmission-efficiency.txt'),
  ]},
  'test-gobject': {},
  'test-job': {'depends': [xmimsim_exe], 'timeout': 1800},
  'test-batch': {'depends': [xmimsim_exe, tool_exes['xmimsim-db']], 'timeout': 3600,
                 'c_args': ['-DHDF5_DATA_DIR="@0@"'.format(meson.current_build_dir())]},
}
if gui_enabled
  tests += {'test-gui-utils-get-solid-angle-from-slits': {'dependencies': [libxmimsim_gui_dep]}}
endif
if ga_enabled
  tests += {'test-google-analytics-tracker': {}}
endif
if opencl_dep.found()
  tests += {'test-xmimsim-cl': {'depends': [xmimsim_cl], 'c_args': [
    '-DXMIMSIM_CL_LIB="@0@"'.format(meson.project_build_root() / 'src'),
  ]}}
endif
if metal_dep.found()
  tests += {'test-xmimsim-metal': {'depends': [xmimsim_metal], 'c_args': [
    '-DXMIMSIM_METAL_LIB="@0@"'.format(meson.project_build_root() / 'src'),
    '-DXMIMSIM_METAL_KERNEL="@0@"'.format(meson.project_build_root() / 'src' / 'xmi_kernels.metallib'),
  ]}}
endif
if get_option('custom-detector-response')
  tests += {'test-custom-detector-response': {
    'depends': [xmimsim_exe, detector_response1, detector_response2],
    'c_args': ['-DCUSTOM_DETECTOR_RESPONSE_DIR="@0@"'.format(meson.project_build_root() / 'custom-detector-response')],
  }}
endif

foreach name, t : tests
  exe = executable(name, name + '.c',
    include_directories: test_inc,
    c_args: t.get('c_args', []),
    dependencies: [libxmimsim_test_dep] + t.get('dependencies', []),
  )
  # The tests download data files into, and write results to, the working
  # directory: run them one at a time, as "make check" did.
  test(name, exe,
    env: test_env,
    workdir: meson.current_build_dir(),
    depends: t.get('depends', []),
    timeout: t.get('timeout', 300),
    is_parallel: false,
  )
endforeach

if have['FGSL10'] or have['FGSL11']
  test('test-poly-solve-quadratic',
    executable('test-poly-solve-quadratic', 'test-poly-solve-quadratic.F90',
      include_directories: test_inc,
      dependencies: [libxmimsim_test_dep, rng_dep],
      link_with: libxmimsim,
    ),
    env: test_env,
    workdir: meson.current_build_dir(),
    is_parallel: false,
  )
endif

if introspection_enabled
  python_gi = find_program('python3', required: false)
  if python_gi.found()
    test('test-gi-xmimsim.py', python_gi,
      args: ['-Wignore', meson.current_source_dir() / 'test-gi-xmimsim.py'],
      env: test_env,
      workdir: meson.current_build_dir(),
      depends: [xmimsim_gir],
      timeout: 1800,
      is_parallel: false,
    )
  endif
endif
