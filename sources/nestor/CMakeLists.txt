set(nestor_sources
  backfill_to_level.F
  calcdigvolumeinradius.F
  calculate_planarlevel.F
  datestringtoseconds.F
  dealloc_dump_field.F
  diff_time.F
  dig_by_criterion.F
  dig_by_time.F
  dump_by_rate_planar.F
  dump_by_rate.F
  dump_by_time_planar.F
  dump_by_time.F
  errmsgandstop.F
  infomessage.F
  initialisenestor.F
  inside_point_2d_d.F
  interfaceinitnestor.F
  interfacerunnestor.F
  intersection.F
  intpol_by_angular_profils.F
  intpol_by_parallel_profils.F
  isactioncompletelydefined.F
  m_interfaces_nestor.F
  m_nestor.f
  m_typedefs_interface.f
  m_typedefs_nestor.f
  mainnestor.F
  my_flush.F
  open_file.F
  parsesteerline.F
  readactiontorestart.F
  readdigactions.F
  readfieldtorestart.F
  readpolygons.F
  readwriterestart.F
  reset_bottom.F
  set_action_defaults.F
  set_by_profiles_values_for.F
  set_reflevel_by_waterlevel.F
  threedigitsnumeral.F
  write_action_visualisation.F
  write_node_info.F
  writeactiontorestart.F
  writefieldtorestart.F
)

add_library(nestor SHARED ${nestor_sources})

target_link_libraries(nestor PUBLIC bief)

if(WIN32)
  install(TARGETS nestor RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS nestor DESTINATION lib)
endif()
