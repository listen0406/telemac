# gretel
set(gretel_sources
  gretel_autop.f
  merge_data.f
)

add_library(gretel SHARED ${gretel_sources})

target_link_libraries(gretel PUBLIC partel)

add_executable(homere_gretel homere_gretel.f)
set_property(TARGET homere_gretel PROPERTY OUTPUT_NAME gretel)
target_link_libraries(homere_gretel PRIVATE gretel)

if(WIN32)
  install(TARGETS gretel RUNTIME DESTINATION bin ARCHIVE DESTINATION lib)
else()
  install(TARGETS gretel DESTINATION lib)
endif()
install(TARGETS homere_gretel DESTINATION bin)

# grehis_autop
add_executable(grehis_autop
  grehis_autop.f
  merge_data_his.f
)
target_link_libraries(grehis_autop PRIVATE bief damocles partel)
install(TARGETS grehis_autop DESTINATION bin)

# gredelhyd_autop
add_executable(gredelhyd_autop gredelhyd_autop.f)
target_link_libraries(gredelhyd_autop PRIVATE bief damocles)
install(TARGETS gredelhyd_autop DESTINATION bin)

# gredelmet_autop
add_executable(gredelmet_autop
  gredel_fdnrst.f
  gredelmet_autop.f
)
target_link_libraries(gredelmet_autop PRIVATE bief damocles)
install(TARGETS gredelmet_autop DESTINATION bin)

# gredelpts_autop
add_executable(gredelpts_autop
  gredelpts_autop.f
  gredelpts_read_dataset.f
)
target_link_libraries(gredelpts_autop PRIVATE bief)
install(TARGETS gredelpts_autop DESTINATION bin)

# gredelseg_autop
add_executable(gredelseg_autop
  gredelpts_read_dataset.f
  gredelseg_autop.f
)
target_link_libraries(gredelseg_autop PRIVATE bief damocles)
install(TARGETS gredelseg_autop DESTINATION bin)
