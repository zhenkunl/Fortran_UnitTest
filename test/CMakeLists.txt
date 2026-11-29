set(
  test_names
  test_core_lifecycle
  test_assertions
  test_array_assertions
)

foreach(test_name IN LISTS test_names)
  add_executable(${test_name} "${CMAKE_CURRENT_SOURCE_DIR}/${test_name}.F90")
  target_link_libraries(${test_name} PRIVATE ${PROJECT_NAME})
  add_test(NAME ${test_name} COMMAND ${test_name})
endforeach()
