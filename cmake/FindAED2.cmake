find_library(AED2_LIBRARY
  NAMES aed2
  PATHS ${AED2ROOT}/lib)

find_path(AED2_INCLUDE_DIR
  NAMES aed2.h
  PATHS ${AED2ROOT}/include)

if(AED2_INCLUDE_DIR)
  # Get AED2 version
  file(STRINGS ${AED2_INCLUDE_DIR}/aed2.h version_line
  REGEX "^#define[ \t]+AED2_VERSION[ \t]+" )
  if("${version_line}" MATCHES
     "AED2_VERSION[ \t]+\"([0-9]+\\.[0-9]+\\.[0-9]+)?\-*[a-zA-Z]*[0-9]*\"")
    set(AED2_VERSION "${CMAKE_MATCH_1}")
  else()
    set(AED2_VERSION "Unknown")
  endif()
endif()

include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(AED2
    REQUIRED_VARS AED2_LIBRARY AED2_INCLUDE_DIR
    VERSION_VAR AED2_VERSION
    HANDLE_COMPONENTS)

if(AED2_FOUND)
  # Check for TELEMAC specific modules
  set(telemac_modules 
    "gclib"
    "gcsolver"
    "gctypes"
    "geochemistry"
    "iron"
    "macrophyte"
    "sedcandi"
    "seddiagenesis"
    "sedeqsolver"
    "sulfur"
    "vode"
  )
  foreach(file ${telemac_modules})
    set(module "aed2_${file}.mod")
    if(NOT EXISTS "${AED2_INCLUDE_DIR}/${module}")
      set(missing_modules "${missing_modules} ${module}")
      set(AED2_FOUND FALSE)
    endif()
  endforeach()
endif()

if(AED2_FOUND)
  set(AED2_LIBRARIES ${AED2_LIBRARY})
  set(AED2_INCLUDE_DIRS ${AED2_INCLUDE_DIR})

  if(NOT TARGET AED2::AED2)
    add_library(AED2::AED2 INTERFACE IMPORTED)
    set_property(TARGET AED2::AED2
                 PROPERTY INTERFACE_LINK_LIBRARIES "${AED2_LIBRARIES}")
    set_property(TARGET AED2::AED2
                 PROPERTY INTERFACE_INCLUDE_DIRECTORIES "${AED2_INCLUDE_DIR}")
  endif()
else()
  # Make find_package friendly
  if(NOT AED2_FIND_QUIETLY)
    if(AED2_FIND_REQUIRED)
      if(missing_modules)
        message(FATAL_ERROR
                "AED2 found but TELEMAC specific modules are missing:${missing_modules}.")
      else()
        message(FATAL_ERROR
                "AED2 required, please specify its location with AED2_ROOT.")
      endif()
    else()
      if(missing_modules)
        message(STATUS
                "AED2 found but TELEMAC specific modules are missing:${missing_modules}.")
      else()
        message(STATUS "AED2 was not found.")
      endif()
    endif()
  endif()
endif()

mark_as_advanced(AED2_INCLUDE_DIR AED2_LIBRARY AED2_VERSION)