set(artemis_sources
  allspec.f
  art_corfon.f
  art_read_bin_frliq.f
  artemis_constants.f
  artemis.f
  berkho.f
  borh.f
  calcfw.f
  calcmn.f
  calcmu.f
  calcqb.f
  calctm.f
  calcue.f
  caldir.f
  calre2.f
  calres.f
  caltetap.f
  calueb2.f
  cntpre.f
  condih.f
  deall_artemis.f
  declarations_artemis.f
  dirale.f
  dismoy.f
  entart.f
  fasp_sp.f
  fcte1.f
  fcte2.f
  fwspec.f
  get_tomspec_dimensions.f
  get_tomspec_value1.f
  get_tomspec_value2.f
  get_tomspec_values.f
  interface_artemis.f
  lecdon_artemis.f
  lissage.f
  masque_artemis.f
  nomvar_artemis.f
  pentco.f
  perale.f
  phbor.f
  point_artemis.f
  radia1.f
  radia2.f
  relaxmu.f
  solvelambda.f
  spd.f
  spe.f
  stirling.f
  stwc1.f
  stwc2.f
  twcal2.f
  twcale.f
  twcclosest.f
  user_art_corfon.f
  user_borh.f
  user_condih_particular.f
  user_condih.f
  user_fwspec.f
  user_utimp_art.f
  utimp_art.f
  xy_tomawac.f
)

add_library(artemis SHARED ${artemis_sources})

target_link_libraries(artemis PUBLIC bief damocles)

add_executable(homere_artemis homere_artemis.f)
set_property(TARGET homere_artemis PROPERTY OUTPUT_NAME artemis)
target_link_libraries(homere_artemis PRIVATE artemis)
if(WIN32)
  target_link_libraries(homere_artemis PRIVATE user_lib_injector)
  target_link_options(homere_artemis PRIVATE "-Wl,--undefined=InjectUserLibrary")
endif()

if(WIN32)
  install(TARGETS artemis RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS artemis DESTINATION lib)
endif()
install(TARGETS homere_artemis DESTINATION bin)
install(
  FILES ${CMAKE_CURRENT_SOURCE_DIR}/artemis.dico
  DESTINATION dictionaries
)
