set(khione_sources
  ad_get_khione.F
  border_icover.f
  borice.f
  condice.f
  declarations_khione.f
  freezeup_khione.f
  friction_khione.f
  interface_khione.f
  lecdon_khione.f
  modz_aerobulks.f90
  nametrac_khione.f
  nomvar_khione.f
  nomvar3d_khione.f
  output_khione.f
  output3d_khione.f
  point_khione.f
  preres_khione.f
  preres3d_khione.f
  section_khione.f
  source_frazil.f
  source_hydro_icover.f
  source_icover.f
  source_rad.f
  source_thermal.f
  thermal_khione.f
  yasmi_khione.f
)

add_library(khione SHARED ${khione_sources})

target_link_libraries(khione PUBLIC bief damocles)

if(WIN32)
  install(TARGETS khione RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS khione DESTINATION lib)
endif()
