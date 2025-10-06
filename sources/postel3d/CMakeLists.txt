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

add_dico_file(postel3d)

add_executable(homere_postel3d homere_postel3d.f)
set_property(TARGET homere_postel3d PROPERTY OUTPUT_NAME postel3d)
target_link_libraries(homere_postel3d PRIVATE postel3d)

add_custom_command(TARGET homere_postel3d
  POST_BUILD
  COMMAND ${CMAKE_COMMAND} -E copy
  $<TARGET_OBJECTS:homere_postel3d> ${OBJECT_DIRECTORY}
  COMMAND_EXPAND_LISTS
)

install(TARGETS postel3d DESTINATION bin)
