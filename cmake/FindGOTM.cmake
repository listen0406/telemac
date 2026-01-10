unset(GOTM_REQUIRED_LIBS)

if(util IN_LIST GOTM_FIND_COMPONENTS)
  find_library(UTIL_LIBRARY
    NAMES util
    PATHS ${GOTMROOT}/lib)
  if(UTIL_LIBRARY)
    list(APPEND GOTM_REQUIRED_LIBS ${UTIL_LIBRARY})
    set(GOTM_util_FOUND TRUE)
  endif()
endif()

if(turbulence IN_LIST GOTM_FIND_COMPONENTS)
  find_library(TURBULENCE_LIBRARY
    NAMES turbulence
    PATHS ${GOTMROOT}/lib)
  if(TURBULENCE_LIBRARY)
    list(APPEND GOTM_REQUIRED_LIBS ${TURBULENCE_LIBRARY})
    set(GOTM_turbulence_FOUND TRUE)
  endif()
endif()

if(gotm_fabm IN_LIST GOTM_FIND_COMPONENTS)
  find_library(GOTM_FABM_LIBRARY
    NAMES gotm_fabm
    PATHS ${GOTMROOT}/lib)
  if(GOTM_FABM_LIBRARY)
    list(APPEND GOTM_REQUIRED_LIBS ${GOTM_FABM_LIBRARY})
    set(GOTM_gotm_fabm_FOUND TRUE)
  endif()
endif()

find_path(GOTM_INCLUDE_DIR
  NAMES gotm_version.mod
  PATHS ${GOTMROOT}/include)

if(GOTM_INCLUDE_DIR)
  # Get GOTM version from the gotm_version module
  file(WRITE
    ${CMAKE_BINARY_DIR}/CMakeTmp/gotm_version.f90
    "program gotm_test
     use gotm_version
     implicit none
      print*,git_commit_id
     end program gotm_test"
   )

  try_run(run_result
    compile_result
    ${CMAKE_BINARY_DIR}
    ${CMAKE_BINARY_DIR}/CMakeTmp/gotm_version.f90
    CMAKE_FLAGS "-DINCLUDE_DIRECTORIES=${GOTM_INCLUDE_DIR}"
    RUN_OUTPUT_VARIABLE GOTM_VERSION
  )

  if(run_result EQUAL 0)
    string(STRIP "${GOTM_VERSION}" GOTM_VERSION)
    string(REPLACE "v" "" GOTM_VERSION "${GOTM_VERSION}")
  else()
    set(GOTM_VERSION "Unknown")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(GOTM
    REQUIRED_VARS GOTM_REQUIRED_LIBS GOTM_INCLUDE_DIR
    VERSION_VAR GOTM_VERSION
    HANDLE_COMPONENTS)

if(GOTM_FOUND)
  set(GOTM_LIBRARIES ${GOTM_REQUIRED_LIBS})
  set(GOTM_INCLUDE_DIRS ${GOTM_INCLUDE_DIR})
  if(NOT TARGET GOTM::util)
    add_library(GOTM::util INTERFACE IMPORTED)
    set_property(TARGET GOTM::util
                 PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${GOTM_INCLUDE_DIR}")
    if(EXISTS "${UTIL_LIBRARY}")
      set_property(TARGET GOTM::util
                   PROPERTY INTERFACE_LINK_LIBRARIES "${UTIL_LIBRARY}")
    endif()
  endif()
  if(NOT TARGET GOTM::turbulence)
    add_library(GOTM::turbulence INTERFACE IMPORTED)
    set_property(TARGET GOTM::turbulence
                 PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${GOTM_INCLUDE_DIR}")
    if(EXISTS "${TURBULENCE_LIBRARY}")
      set_property(TARGET GOTM::turbulence
                   PROPERTY INTERFACE_LINK_LIBRARIES "${TURBULENCE_LIBRARY}")
    endif()
  endif()
  if(NOT TARGET GOTM::gotm_fabm)
    add_library(GOTM::gotm_fabm INTERFACE IMPORTED)
    set_property(TARGET GOTM::gotm_fabm
                 PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${GOTM_INCLUDE_DIR}")
    if(EXISTS "${GOTM_FABM_LIBRARY}")
      set_property(TARGET GOTM::gotm_fabm
                   PROPERTY INTERFACE_LINK_LIBRARIES "${GOTM_FABM_LIBRARY}")
    endif()
  endif()
else()
  # Make find_package friendly
  if(NOT GOTM_FIND_QUIETLY)
    if(GOTM_FIND_REQUIRED)
      message(FATAL_ERROR
              "GOTM required, please specify its location with GOTM_ROOT.")
    else()
      message(STATUS "GOTM was not found.")
    endif()
  endif()
endif()

mark_as_advanced(GOTM_INCLUDE_DIR GOTM_FABM_LIBRARY TURBULENCE_LIBRARY UTIL_LIBRARY)
