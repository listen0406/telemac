set(special_sources
  blanc2uscore.f
  check_allocate.f
  check_call.f
  declarations_special.F
  extens.f
  get_free_id.f
  get_nodes_per_element.f
  gracestop.f
  i2str.f
  plante.F
  print_header.f
  read_ref_date.f
  skip_comment_line.f
  sumtwo.f
  write_error.f
)

add_library(special SHARED ${special_sources})

if(MPI_FOUND)
  target_link_libraries(special PUBLIC MPI::MPI_Fortran)
  target_compile_definitions(special PUBLIC HAVE_MPI)
endif()

if(WIN32)
  install(TARGETS special RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS special DESTINATION lib)
endif()
