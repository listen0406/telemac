set(stbtel_sources
  check_coord_precision.f
  circul.f
  converter.f
  cordep.f
  declarations_stbtel.F
  decoup.f
  deparr.f
  divise.f
  dynami.f
  echele.f
  ecrsel.f
  elmpb.f
  elmsec.f
  extrac.f
  fill_lim.f
  fm3sel.f
  imprim.f
  iniadc.f
  inifas.f
  inisel.f
  inisim.f
  inistb.f
  initri.f
  interface_stbtel.f
  interp.f
  lecadc.f
  lecdon_stbtel.f
  lecfas.f
  lecfon.f
  lecsel.f
  lecsellim.f
  lecsim.f
  lecstb.f
  lectri.f
  point_stbtel.f
  presel.f
  projec.f
  ranbo.f
  refine_mesh.f
  remail.f
  renum.f
  shufle.f
  stbtel.f
  surcon.f
  verifi.f
  verifs.f
  writesellim.f
)

add_library(stbtel SHARED ${stbtel_sources})

target_link_libraries(stbtel PUBLIC bief damocles)

add_executable(homere_stbtel homere_stbtel.f)
set_property(TARGET homere_stbtel PROPERTY OUTPUT_NAME stbtel)
target_link_libraries(homere_stbtel PRIVATE stbtel)
if(WIN32)
  target_link_libraries(homere_stbtel PRIVATE user_lib_injector)
  target_link_options(homere_stbtel PRIVATE "-Wl,--undefined=InjectUserLibrary")
endif()

if(WIN32)
  install(TARGETS stbtel RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS stbtel DESTINATION lib)
endif()
install(TARGETS homere_stbtel DESTINATION bin)
install(
  FILES ${CMAKE_CURRENT_SOURCE_DIR}/stbtel.dico
  DESTINATION dictionaries
)
