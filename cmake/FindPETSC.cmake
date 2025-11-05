# If unset, try environment
if(NOT PETSC_DIR)
  set(PETSC_DIR $ENV{PETSC_DIR})
endif(NOT PETSC_DIR)
if(NOT PETSC_ARCH)
  set(PETSC_ARCH $ENV{PETSC_ARCH})
endif(NOT PETSC_ARCH)


find_library(PETSC_LIBRARY
  NAMES petsc
  HINTS ${PETSC_DIR}/${PETSC_ARCH}/lib)

find_path(PETSC_FORTRAN_INCLUDE_DIR
  NAMES petsc.mod
  HINTS ${PETSC_DIR}/${PETSC_ARCH}/include)

find_path(PETSC_INCLUDE_DIR
  NAMES petsc/finclude/petsc.h
  HINTS ${PETSC_DIR}/include)

if(PETSC_FORTRAN_INCLUDE_DIR)
  # Check the availability of Fortran interfaces
  if(NOT EXISTS "${PETSC_FORTRAN_INCLUDE_DIR}/petsc.mod")
    message(${PETSC_FORTRAN_INCLUDE_DIR})
    message(FATAL_ERROR "PETSC found, but the Fortran interface petsc.mod is missing")
  endif()
  # Get PETSC version
  execute_process(COMMAND "${PETSC_DIR}/lib/petsc/bin/petscversion" OUTPUT_VARIABLE PETSC_VERSION)
endif()

if(PETSC_INCLUDE_DIR)
  # Check the availability of  interfaces
  if(NOT EXISTS "${PETSC_INCLUDE_DIR}/petsc/finclude/petsc.h")
    message(${PETSC_INCLUDE_DIR})
    message(FATAL_ERROR "PETSC found, but the interface petsc/finclude/petsc.h is missing")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(PETSC
    REQUIRED_VARS PETSC_LIBRARY PETSC_INCLUDE_DIR
    VERSION_VAR PETSC_VERSION
    HANDLE_COMPONENTS)
    
if(PETSC_FOUND)

  set(PETSC_LIBRARIES ${PETSC_LIBRARY})
  set(PETSC_INCLUDE_DIRS ${PETSC_INCLUDE_DIR} ${PETSC_FORTRAN_INCLUDE_DIR})

  if(NOT TARGET PETSC::PETSC)
    add_library(PETSC::PETSC INTERFACE IMPORTED)
    set_property(TARGET PETSC::PETSC PROPERTY INTERFACE_LINK_LIBRARIES "${PETSC_LIBRARIES}")
    set_property(TARGET PETSC::PETSC PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${PETSC_FORTRAN_INCLUDE_DIR}" "${PETSC_INCLUDE_DIR}")
  endif()
endif(PETSC_FOUND)

mark_as_advanced(PETSC_INCLUDE_DIR PETSC_LIBRARY PETSC_VERSION)

