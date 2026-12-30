# Unit tests using the test-drive framework
# test-drive source (testdrive.F90) is vendored directly — single file, no DLL issues.

test_srcs = files(
  'testdrive.F90',
  'test_fixtures.F90',
  'test_timer.F90',
  'test_allocatable_string.F90',
  'test_exceptions.F90',
  'test_gash.F90',
  'test_datetime.F90',
  'test_fao56.F90',
  'test_constants_and_conversions.F90',
  'test_fstring_list.F90',
  'test_parameters.F90',
  'test_solar_calculations.F90',
  'tester.F90',
)

swbtest = executable('swbtest',
  sources: test_srcs,
  link_with: [swb_library],
  link_language: 'fortran',
  dependencies: swb_deps,
  install: true,
)

# Register all tests as a single run
test('All unit tests', swbtest, workdir: meson.current_source_dir())

# Register individual suites for selective execution
foreach suite : ['timer', 'allocatable_string', 'exceptions', 'gash', 'datetime', 'fao56', 'constants', 'fstring_list', 'parameters', 'solar']
  test(suite, swbtest, args: suite, workdir: meson.current_source_dir())
endforeach

netcdf_time = executable('test_netcdf_time',
  sources: 'test_netcdf_time.F90',
  link_with: [swb_library],
  link_language: 'fortran',
  dependencies: swb_deps,
)
test('netcdf_time', netcdf_time)
