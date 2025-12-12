set(partel_sources
  c_binding.F
  declarations_partel.f
  mod_compute_boundary_and_interface.f
  mod_handle_friction_zones.f
  mod_handle_sections.f
  mod_handle_weirs.f
  mod_hash_table.F
  mod_init_dataval.f
  mod_numbering_open_boundaries.f
  mod_write_solutions.f
  parres.f
  partel.F
  partitioner.F
)

add_library(partel SHARED ${partel_sources})

target_link_libraries(partel PUBLIC bief damocles)
if(METIS_FOUND)
  target_link_libraries(partel PUBLIC METIS::METIS)
endif()

add_executable(homere_partel homere_partel.f)
set_property(TARGET homere_partel PROPERTY OUTPUT_NAME partel)
target_link_libraries(homere_partel PRIVATE partel)

if(WIN32)
  install(TARGETS partel RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS partel DESTINATION lib)
endif()
install(TARGETS homere_partel DESTINATION bin)

# partel_para
add_executable(partel_para
  partitioner_para.F
  partel_para.F
)

target_link_libraries(partel_para PRIVATE bief damocles)
if(METIS_FOUND)
  target_link_libraries(partel_para PRIVATE METIS::METIS)
endif()

install(TARGETS partel_para DESTINATION bin)

# partel_prelim
add_executable(partel_prelim
  partel_prelim.F
)

target_link_libraries(partel_prelim PRIVATE partel)

install(TARGETS partel_prelim DESTINATION bin)
