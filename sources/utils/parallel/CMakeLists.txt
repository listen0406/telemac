set(parallel_sources
  declarations_parallel.F
  interface_parallel.F
  org_charac_type_alg.F
  org_charac_type_oil.F
  org_charac_type1.F
  p_dmax_array.F
  p_dmax.F
  p_dmin_array.F
  p_dmin.F
  p_dread.F
  p_dsum.F
  p_dsumerr.F
  p_dwrit.F
  p_exit.F
  p_imax_array.F
  p_imax.F
  p_imin.F
  p_init.F
  p_iread.F
  p_ireadi.F
  p_ireadi8.F
  p_isum_array.F
  p_isum.F
  p_iwrit.F
  p_iwriti.F
  p_iwriti8.F
  p_mpi_alltoall.F
  p_mpi_alltoallv_alg.F
  p_mpi_alltoallv_charac.F
  p_mpi_alltoallv_i.F
  p_mpi_alltoallv_oil.F
  p_mpi_type_commit.F
  p_mpi_type_create_struct.F
  p_mpi_type_free.F
  p_mpi_type_get_extent.F
  p_sync.F
  p_time.F
  p_wait_paraco.F
)

add_library(parallel SHARED ${parallel_sources})

target_link_libraries(parallel PUBLIC special)

if(MPI_FOUND)
  target_link_libraries(parallel PUBLIC MPI::MPI_Fortran)
  target_compile_definitions(parallel PUBLIC HAVE_MPI)
endif()

if(WIN32)
  install(TARGETS parallel RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS parallel DESTINATION lib)
endif()
