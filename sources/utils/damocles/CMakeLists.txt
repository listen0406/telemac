set(damocles_sources
  aidelu.f
  carlu.f
  classe.f
  cmd.f
  damoc.f
  damocle.f
  damocles.f
  declarations_damocles.f
  dico_data.f
  dico.f
  influ.f
  intlu.f
  loglu.f
  longlu.f
  majus.f
  myaidelu.f
  mycarlu.f
  next.f
  precar.f
  prev.f
  preval.f
  realu.f
  shell_string.f
  utils_cata.f
  utils_latex.f
)

add_library(damocles SHARED ${damocles_sources})

target_link_libraries(damocles PUBLIC special)

add_executable(homere_damocles homere_damocles.f)
set_property(TARGET homere_damocles PROPERTY OUTPUT_NAME damocles)
target_link_libraries(homere_damocles PRIVATE damocles)

if(WIN32)
  install(TARGETS damocles RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS damocles DESTINATION lib)
endif()
install(TARGETS homere_damocles DESTINATION bin)
