set(tomawac_sources
  anacos.f
  anamar.f
  anaven.f
  angles.f
  bnd_spectra.f
  bornes.f
  breakfreq.f
  condiw.f
  conw4d.f
  conwac.f
  cormar.f
  couple.f
  couuti.f
  cqueue.f
  deall_tomawac.f
  declarations_tomawac.f
  delfra.f
  diffrac.f
  dir_spread.f
  dump2d.f
  ecrete.f
  ecrspe.f
  f1f1f1.f
  fbott3d.f
  fdiss3d.f
  fdissk.f
  filt_sa.f
  foncro.f
  fpread.f
  frem01.f
  frem02.f
  fremoy.f
  frepic.f
  fric3d.f
  frmset.f
  fsprd1.f
  fsprd2.f
  fsprd3.f
  gammln.f
  gauleg.f
  ifabtom.f
  impr.f
  iniphy.f
  initab.f
  intang.f
  interface_tomawac.f
  invert.f
  kerbou.f
  kmoye2.f
  kmoyen.f
  lecdoi.f
  lecdon.f
  lecdon_tomawac.f
  lecsui.f
  lecventi.f
  limit_by_dep.f
  limit_celerity.f
  limite.f
  limwac.f
  maruti.f
  moudiss.f
  nomvar_tomawac.f
  noudon.f
  nouven.f
  point_tomawac.f
  predif.f
  prenl1.f
  prenl2.f
  prenl3.f
  prepro.f
  preqt2.f
  propa.f
  qbbj78.f
  qbrek1.f
  qbrek10.f
  qbrek2.f
  qbrek20.f
  qbrek3.f
  qbrek4.f
  qbrek40.f
  qdscur.f
  qdscur20.f
  qfrot1.f
  qgauss.f
  qmout1.f
  qmout2.f
  qnlin1.f
  qnlin2.f
  qnlin3.f
  qporos.f
  qtria1.f
  qtria10.f
  qtria2.f
  qveg.f
  qwind1.f
  qwind2.f
  qwind3.f
  qwindl.f
  radiat.f
  read_poly.f
  read_spectra_coords.f
  reflect.f
  rpi_intr.f
  rpi_invr.f
  semimp.f
  smallscalebwc.f
  sor3d.f
  speini.f
  spejon.f
  spetma.f
  stress.f
  surface_roller.f
  tautot.f
  tetmoy.f
  tetpic.f
  tom_corfon.f
  totnrj.f
  transf.f
  user_anacos.f
  user_anamar.f
  user_anaven.f
  user_current.f
  user_dump2d.f
  user_limwac.f
  user_tide.f
  user_tom_corfon.f
  user_wind.f
  ustar1.f
  ustar2.f
  uvstokes.f
  venuti.f
  vitfon.f
  wac.F
  wac_init.F
  windiss1.f
  windiss2.f
  windiss3.f
  wipj.f
  wnscou.f
  wpower.f
)

add_library(tomawac SHARED ${tomawac_sources})

target_link_libraries(tomawac PUBLIC bief damocles ad_tomawac)

add_executable(homere_tomawac homere_tomawac.F)
set_property(TARGET homere_tomawac PROPERTY OUTPUT_NAME tomawac)
target_link_libraries(homere_tomawac PRIVATE tomawac)
if(WIN32)
  target_link_libraries(homere_tomawac PRIVATE user_lib_injector)
  target_link_options(homere_tomawac PRIVATE "-Wl,--undefined=InjectUserLibrary")
endif()

if(WIN32)
  install(TARGETS tomawac RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS tomawac DESTINATION lib)
endif()
install(TARGETS homere_tomawac DESTINATION bin)
install(
  FILES ${CMAKE_CURRENT_SOURCE_DIR}/tomawac.dico
  DESTINATION dictionaries
)
