set(
  test_names
  test_core_lifecycle
  test_assertions
  test_array_assertions
  test_macros
  test_report_cli_junit
)

foreach(test_name IN LISTS test_names)
  add_executable(${test_name} "${CMAKE_CURRENT_SOURCE_DIR}/${test_name}.F90")
  target_link_libraries(${test_name} PRIVATE ${PROJECT_NAME})
  add_test(NAME ${test_name} COMMAND ${test_name})
endforeach()

# CLI test: run test_report_cli_junit with CLI flags (--filter, --no-color, --quiet, --junit)
add_test(
  NAME test_cli_flags
  COMMAND test_report_cli_junit --filter=cli_pass --no-color --quiet --junit=cli_report.xml
)

# Exit-code test: verify a failing suite returns non-zero exit code (WILL_FAIL)
add_executable(test_expected_fail "${CMAKE_CURRENT_SOURCE_DIR}/test_expected_fail.F90")
target_link_libraries(test_expected_fail PRIVATE ${PROJECT_NAME})
add_test(NAME test_expected_fail COMMAND test_expected_fail)
set_tests_properties(test_expected_fail PROPERTIES WILL_FAIL TRUE)
