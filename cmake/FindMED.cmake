find_library(MED_LIBRARY
  NAMES med
  PATHS ${MEDROOT}/lib)

find_library(MEDFWRAP_LIBRARY
  NAMES medfwrap
  PATHS ${MEDROOT}/lib)

find_path(MED_INCLUDE_DIR
  NAMES med.h
  PATHS ${MEDROOT}/include)

if(MED_INCLUDE_DIR)
  # Check the availability of Fortran interfaces
  if(NOT EXISTS "${MED_INCLUDE_DIR}/med.hf")
    message(${MED_INCLUDE_DIR})
    message(FATAL_ERROR "MED found, but the Fortran interface med.hf is missing")
  endif()
  if(NOT EXISTS "${MED_INCLUDE_DIR}/med_parameter.hf")
    message(FATAL_ERROR "MED found, but the Fortran interface med_parameter.hf is missing")
  endif()
  # Get MED version
  file(STRINGS "${MED_INCLUDE_DIR}/med.h" version_file
    REGEX "#define[ \t]MED_(MAJOR_NUM|MINOR_NUM|RELEASE_NUM).*")
  if (NOT version_file)
    message(FATAL_ERROR "MED found, but main header med.h is missing")
  endif()
  list(GET version_file 0 major_line)
  list(GET version_file 1 minor_line)
  list(GET version_file 2 patch_line)
  string(REGEX REPLACE "^#define[ \t]+MED_MAJOR_NUM[ \t]+([0-9]+)$" "\\1" MED_VERSION_MAJOR ${major_line})
  string(REGEX REPLACE "^#define[ \t]+MED_MINOR_NUM[ \t]+([0-9]+)$" "\\1" MED_VERSION_MINOR ${minor_line})
  string(REGEX REPLACE "^#define[ \t]+MED_RELEASE_NUM[ \t]+([0-9]+)$" "\\1" MED_VERSION_PATCH ${patch_line})
  set(MED_VERSION ${MED_VERSION_MAJOR}.${MED_VERSION_MINOR}.${MED_VERSION_PATCH})
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(MED
    REQUIRED_VARS MED_LIBRARY MED_INCLUDE_DIR
    VERSION_VAR MED_VERSION
    HANDLE_COMPONENTS)

if(MED_FOUND)
  if(MEDFWRAP_LIBRARY STREQUAL "MEDFWRAP_LIBRARY-NOTFOUND")
    set(MEDFWRAP_LIBRARY "")
  endif()

  set(MED_LIBRARIES ${MED_LIBRARY} ${MEDFWRAP_LIBRARY})
  set(MED_INCLUDE_DIRS ${MED_INCLUDE_DIR})

  if(NOT TARGET MED::MED)
    add_library(MED::MED INTERFACE IMPORTED)
    set_property(TARGET MED::MED PROPERTY INTERFACE_LINK_LIBRARIES "${MED_LIBRARIES}")
    set_property(TARGET MED::MED PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${MED_INCLUDE_DIR}")
  endif()
endif(MED_FOUND)

mark_as_advanced(MED_INCLUDE_DIR MED_LIBRARY MED_VERSION)