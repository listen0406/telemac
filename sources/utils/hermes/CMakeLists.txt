set(hermes_sources
  add_data.f90
  close_bnd.f90
  close_mesh.f90
  ecri2.f90
  get_bnd_color.f90
  get_bnd_connectivity.f90
  get_bnd_ipobo.f90
  get_bnd_nelem.f90
  get_bnd_npoin.f90
  get_bnd_numbering.f90
  get_bnd_value.f90
  get_data_ntimestep.f90
  get_data_nvar.f90
  get_data_time.f90
  get_data_timestep.f90
  get_data_value.f90
  get_data_var_list.f90
  get_mesh_connectivity.f90
  get_mesh_coord.f90
  get_mesh_date.f90
  get_mesh_dimension.f90
  get_mesh_l2g_numbering.f90
  get_mesh_nelem.f90
  get_mesh_nplan.f90
  get_mesh_npoin.f90
  get_mesh_npoin_per_element.f90
  get_mesh_nptir.f90
  get_mesh_orig.f90
  get_mesh_title.f90
  hash_table.f90
  hermes_index_file.f90
  interface_hermes.f90
  lib_vtk_io.F
  lit.F90
  open_bnd.f90
  open_mesh.f90
  set_bnd.f90
  set_header.f90
  set_mesh.f90
  transfer_group_info.f90
  transfer_group_part_info.f90
  update_data_mesh.f90
  utils_cgns.F90
  utils_med.F90
  utils_serafin.F90
  utils_vtk.F90
)

add_library(hermes SHARED ${hermes_sources})

target_link_libraries(hermes PUBLIC special)
if(USE_MED)
  target_link_libraries(hermes PUBLIC MED::MED)
  target_compile_definitions(hermes PUBLIC HAVE_MED)
endif()

if(WIN32)
  install(TARGETS hermes RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS hermes DESTINATION lib)
endif()

if(BUILD_HERMES_WRAPPING)
  # List of Fortran files to wrap in Python
  set(hermes_api_sources
    add_data.f90
    close_bnd.f90
    close_mesh.f90
    get_bnd_color.f90
    get_bnd_connectivity.f90
    get_bnd_ipobo.f90
    get_bnd_nelem.f90
    get_bnd_npoin.f90
    get_bnd_numbering.f90
    get_bnd_value.f90
    get_data_ntimestep.f90
    get_data_nvar.f90
    get_data_time.f90
    get_data_value.f90
    get_data_var_list2.f90
    get_endianess.f90
    get_error_message.f90
    get_file_format.f90
    get_mesh_connectivity.f90
    get_mesh_coord.f90
    get_mesh_date.f90
    get_mesh_dimension.f90
    get_mesh_l2g_numbering.f90
    get_mesh_nelem.f90
    get_mesh_nplan.f90
    get_mesh_npoin_per_element.f90
    get_mesh_npoin.f90
    get_mesh_nptir.f90
    get_mesh_orig.f90
    get_mesh_title.f90
    open_bnd.f90
    open_mesh.f90
    set_bnd.f90
    set_endianess.f90
    set_header.f90
    set_mesh.f90
    transfer_group_info.f90
  )

  # Full path to sources to be processed by F2PY
  list(TRANSFORM hermes_api_sources PREPEND "${CMAKE_CURRENT_SOURCE_DIR}/" OUTPUT_VARIABLE f2py_sources)

  # Generate the wrapper files
  add_custom_command(
    OUTPUT _hermesmodule.c _hermes-f2pywrappers2.f90
    COMMAND Python::Interpreter -m numpy.f2py
            ${f2py_sources}
            -m _hermes --lower --quiet
    COMMAND cmake -E touch _hermes-f2pywrappers2.f90
    VERBATIM
    DEPENDS ${f2py_sources})

  python_add_library(
    _hermes
    MODULE
    WITH_SOABI
    "${CMAKE_CURRENT_BINARY_DIR}/_hermesmodule.c"
    "${CMAKE_CURRENT_BINARY_DIR}/_hermes-f2pywrappers2.f90"
    "${F2PY_INCLUDE_DIR}/fortranobject.c"
    "get_data_var_list2.f90"
    "get_endianess.f90"
    "get_error_message.f90"
    "get_file_format.f90"
    "set_endianess.f90"
  )

  target_include_directories(_hermes PRIVATE ${NUMPY_INCLUDE_DIR} ${F2PY_INCLUDE_DIR} ${CMAKE_Fortran_MODULE_DIRECTORY})
  target_link_libraries(_hermes PRIVATE Python::NumPy hermes)

  if(WIN32)
    install(TARGETS _hermes DESTINATION bin)
  else()
    install(TARGETS _hermes DESTINATION lib)
  endif()
endif()
