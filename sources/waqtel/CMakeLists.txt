set(waqtel_sources
  algae_death.f
  algae_growth.f
  calcs2d_biomass.f
  calcs2d_degradation.f
  calcs2d_eutro.f
  calcs2d_micropol.f
  calcs2d_o2.f
  calcs2d_thermic.f
  calcs3d_aed2.F
  calcs3d_biomass.f
  calcs3d_degradation.f
  calcs3d_eutro.f
  calcs3d_micropols.f
  calcs3d_micropolv.f
  calcs3d_o2.f
  calcs3d_thermics.f
  calcs3d_thermicv.f
  deall_waqtel.f
  declarations_waqtel.f
  depos_fx.f
  erosion_fx.f
  exchange_with_atmosphere.f
  fv_aed2_csv_reader.F90
  fv_zones.F90
  interface_waqtel.f
  lecdon_waqtel.f
  nametrac_waqtel.F
  nuteff.f
  point_waqtel.f
  ray_effect_3d.f
  ray_effect.f
  reaer.f
  satur_o2.f
  source_waq.F
  t3d_aed2.F90
  t3d_construct_aed2.F90
  taub_waqtel.f
  user_calcs2d_degradation.f
  user_calcs3d_degradation.f
  yasmi_waq.f
)

add_library(waqtel SHARED ${waqtel_sources})

target_link_libraries(waqtel PUBLIC bief)
if(USE_AED2)
  target_link_libraries(waqtel PUBLIC AED2::AED2)
  target_compile_definitions(waqtel PUBLIC HAVE_AED2)
endif()

if(WIN32)
  install(TARGETS waqtel RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS waqtel DESTINATION lib)
endif()
