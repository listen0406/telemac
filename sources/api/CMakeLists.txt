set(api_sources
  api_handle_error.f90
  api_handle_var_art.f90
  api_handle_var_t2d.f90
  api_handle_var_t3d.f90
  api_handle_var_wac.f90
  api_instance_art.f90
  api_instance_t2d.f90
  api_instance_t3d.f90
  api_instance_wac.f90
  api_interface.f90
  api_run_art.f90
  api_run_t2d.f90
  api_run_t3d.f90
  api_run_wac.f90
)

add_library(api SHARED ${api_sources})

target_link_libraries(api PUBLIC artemis telemac2d telemac3d tomawac gretel)

if(WIN32)
  install(TARGETS api RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS api DESTINATION lib)
endif()

if(BUILD_TELAPY)
  # List of Fortran files to wrap in Python
  set(telapy_sources
    api_handle_error.f90
    api_handle_var_art.f90
    api_handle_var_t2d.f90
    api_handle_var_t3d.f90
    api_handle_var_wac.f90
    api_interface.f90
  )

  # Full path to sources to be processed by F2PY
  list(TRANSFORM telapy_sources PREPEND "${CMAKE_CURRENT_SOURCE_DIR}/" OUTPUT_VARIABLE f2py_sources)

  # Functions that F2PY should not wrap
  set(ignored_functions)
  foreach(short IN ITEMS t2d t3d art wac)
    list(APPEND ignored_functions
      get_boolean_${short}_d set_boolean_${short}_d
      get_integer_${short}_d set_integer_${short}_d
      get_double_${short}_d set_double_${short}_d
      get_string_${short}_d set_string_${short}_d
      get_double_array_${short}_d set_double_array_${short}_d
      get_integer_array_${short}_d set_integer_array_${short}_d
      get_var_size_${short}_d get_var_type_${short}_d
    )
  endforeach()

  # Generate the wrapper files
  add_custom_command(
    OUTPUT _apimodule.c _api-f2pywrappers2.f90
    COMMAND Python::Interpreter -m numpy.f2py
            ${f2py_sources} skip: ${ignored_functions} :
            -m _api --lower --quiet
    COMMAND cmake -E touch _api-f2pywrappers2.f90
    VERBATIM
    DEPENDS ${f2py_sources})

  python_add_library(
    _api
    MODULE
    WITH_SOABI
    "${CMAKE_CURRENT_BINARY_DIR}/_apimodule.c"
    "${CMAKE_CURRENT_BINARY_DIR}/_api-f2pywrappers2.f90"
    "${F2PY_INCLUDE_DIR}/fortranobject.c"
  )

  target_include_directories(_api PRIVATE ${NUMPY_INCLUDE_DIR} ${F2PY_INCLUDE_DIR} ${CMAKE_Fortran_MODULE_DIRECTORY})
  target_link_libraries(_api PRIVATE Python::NumPy api)
 
  if(WIN32)
    install(TARGETS _api DESTINATION bin)
  else()
    install(TARGETS _api DESTINATION lib)
  endif()
endif()
