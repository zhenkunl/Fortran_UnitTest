cmake_minimum_required(VERSION 3.12)

project("fortran_unittest" LANGUAGES "Fortran" VERSION "2.0.0")

set(FORTRAN_UNITTEST_IS_TOP_LEVEL FALSE)
if(CMAKE_SOURCE_DIR STREQUAL CMAKE_CURRENT_SOURCE_DIR)
  set(FORTRAN_UNITTEST_IS_TOP_LEVEL TRUE)
endif()

option(INSTALL_PROJECT "Whether this project should be installed" TRUE)
option(BUILD_SHARED_LIBS "Whether shared libraries should be built" TRUE)
option(BUILD_TESTING "Whether the test suite should be built" ${FORTRAN_UNITTEST_IS_TOP_LEVEL})

include(GNUInstallDirs)
include(CheckFortranSourceCompiles)
include(cmake/compilers.cmake)

check_fortran_source_compiles("
  program check_r16
    use iso_fortran_env, only: real128
    real(real128) :: x
    x = 1.0_real128
  end program
" FORTRAN_UNITTEST_HAS_REAL128 SRC_EXT F90)

# Dependency: prefer installed fortran_string >= 2.0, fallback to submodule
find_package(fortran_string 2.0 QUIET)
if(NOT fortran_string_FOUND)
  if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/lib/Fortran_String/CMakeLists.txt")
    message(STATUS "fortran_string not found externally; building bundled lib/Fortran_String")
    add_subdirectory("lib/Fortran_String")
  else()
    message(FATAL_ERROR
      "fortran_string >= 2.0 not found. Install Fortran_String or run: "
      "git submodule update --init --recursive"
    )
  endif()
endif()

add_subdirectory("src")

# Unified interface target
add_library("${PROJECT_NAME}" INTERFACE)
target_link_libraries("${PROJECT_NAME}" INTERFACE "${PROJECT_NAME}-lib")
add_library("${PROJECT_NAME}::${PROJECT_NAME}" ALIAS "${PROJECT_NAME}")

if(INSTALL_PROJECT)
  install(
    TARGETS
    "${PROJECT_NAME}"
    EXPORT
    "${PROJECT_NAME}-targets"
    LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
    ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
  )

  include(cmake/install.cmake)
endif()

if(BUILD_TESTING AND FORTRAN_UNITTEST_IS_TOP_LEVEL)
  enable_testing()
  add_subdirectory("test")
endif()