add_executable(identify_liq_bnd identify_liq_bnd.f)
target_link_libraries(identify_liq_bnd PRIVATE partel)

install(TARGETS identify_liq_bnd DESTINATION bin)
