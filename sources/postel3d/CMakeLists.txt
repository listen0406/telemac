set(postel3d_sources
  coupeh.f
  coupev.f
  declarations_postel3d.f
  ecrdeb.f
  exten1.f
  exten2.f
  interface_postel3d.f
  lecdon_postel3d.f
  lecr3d.f
  point_postel3d.f
  postel3d.f
  pre2dh.f
  pre2dv.f
)

add_library(postel3d SHARED ${postel3d_sources})

target_link_libraries(postel3d PUBLIC bief damocles)

add_executable(homere_postel3d homere_postel3d.f)
set_property(TARGET homere_postel3d PROPERTY OUTPUT_NAME postel3d)
target_link_libraries(homere_postel3d PRIVATE postel3d)
if(WIN32)
  target_link_libraries(homere_postel3d PRIVATE user_lib_injector)
  target_link_options(homere_postel3d PRIVATE "-Wl,--undefined=InjectUserLibrary")
endif()

if(WIN32)
  install(TARGETS postel3d RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS postel3d DESTINATION lib)
endif()
install(
  FILES ${CMAKE_CURRENT_SOURCE_DIR}/postel3d.dico
  DESTINATION dictionaries
)
