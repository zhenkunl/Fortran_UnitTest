set(dir "${CMAKE_CURRENT_SOURCE_DIR}")

set(
  srcs
  "${dir}/unittest_types.F90"
  "${dir}/submodules/unittest_lifecycle.F90"
  "${dir}/submodules/unittest_assert_scalar.F90"
  "${dir}/submodules/unittest_assert_near.F90"
  "${dir}/submodules/unittest_assert_relational.F90"
  "${dir}/submodules/unittest_assert_string.F90"
  "${dir}/submodules/unittest_assert_array.F90"
  "${dir}/submodules/unittest_report.F90"
  "${dir}/submodules/unittest_cli.F90"
  "${dir}/unittest.F90"
)

set(
  MODULE_OUTPUT_DIR
  "${CMAKE_CURRENT_BINARY_DIR}/include"
)

add_library(
  "${PROJECT_NAME}-lib"
  ${srcs}
)

if(APPLE)
  set(_relocatable_rpath "@loader_path")
else()
  set(_relocatable_rpath "$ORIGIN")
endif()

set_target_properties(
  "${PROJECT_NAME}-lib"
  PROPERTIES
  POSITION_INDEPENDENT_CODE TRUE
  OUTPUT_NAME "${PROJECT_NAME}"
  VERSION "${PROJECT_VERSION}"
  SOVERSION "${PROJECT_VERSION_MAJOR}"
  Fortran_MODULE_DIRECTORY "${MODULE_OUTPUT_DIR}"
  INSTALL_RPATH "${_relocatable_rpath}"
)

if(FORTRAN_UNITTEST_HAS_REAL128)
  target_compile_definitions(
    "${PROJECT_NAME}-lib"
    PUBLIC
    FORTRAN_UNITTEST_HAS_REAL128
  )
endif()

target_link_libraries(
  "${PROJECT_NAME}-lib"
  PUBLIC
  $<BUILD_INTERFACE:fortran_string::fortran_string>
)

target_include_directories(
  "${PROJECT_NAME}-lib"
  INTERFACE
  $<BUILD_INTERFACE:${MODULE_OUTPUT_DIR}>
  $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/../include>
  $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
)

if(INSTALL_PROJECT)
  install(
    TARGETS
    "${PROJECT_NAME}-lib"
    EXPORT
    "${PROJECT_NAME}-targets"
    LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
    ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
  )
  install(
    FILES
    "${MODULE_OUTPUT_DIR}/unittest.mod"
    "${MODULE_OUTPUT_DIR}/unittest_types.mod"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/unittest_macros.inc"
    DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
  )
endif()
