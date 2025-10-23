add_library(ad_tomawac STATIC
  ad_tomawac_begin.f
  ad_tomawac_end.f
  ad_tomawac_initialisation_begin.f
  ad_tomawac_initialisation_end.f
  ad_tomawac_main_finalize.f
  ad_tomawac_main_init.f
  ad_tomawac_timestep_begin.f
  ad_tomawac_timestep_end.f
)

target_link_libraries(ad_tomawac PUBLIC special)

add_library(ad_telemac2d STATIC
  ad_gaia_begin.f
  ad_gaia_end.f
  ad_gaia_initialisation_begin.f
  ad_gaia_initialisation_end.f
  ad_gaia_looprecords_begin.f
  ad_gaia_looprecords_end.f
  ad_gaia_subiteration_begin.f
  ad_gaia_subiteration_end.f
  ad_gaia_timestep_begin.f
  ad_gaia_timestep_end.f
  ad_telemac2d_begin.f
  ad_telemac2d_end.f
  ad_telemac2d_initialisation_begin.f
  ad_telemac2d_initialisation_end.f
  ad_telemac2d_main_after_lecdon_gaia.f
  ad_telemac2d_main_after_lecdon_telemac2d.f
  ad_telemac2d_main_after_lecdon_tomawac.f
  ad_telemac2d_main_finalize.f
  ad_telemac2d_main_init.f
  ad_telemac2d_subiteration_begin.f
  ad_telemac2d_subiteration_end.f
  ad_telemac2d_timestep_begin.f
  ad_telemac2d_timestep_end.f
  ad_tomawac_begin.f
  ad_tomawac_end.f
  ad_tomawac_initialisation_begin.f
  ad_tomawac_initialisation_end.f
  ad_tomawac_timestep_begin.f
  ad_tomawac_timestep_end.f
)

target_link_libraries(ad_telemac2d PUBLIC special)

add_library(ad_telemac3d STATIC
  ad_gaia_begin.f
  ad_gaia_end.f
  ad_gaia_initialisation_begin.f
  ad_gaia_initialisation_end.f
  ad_gaia_looprecords_begin.f
  ad_gaia_looprecords_end.f
  ad_gaia_subiteration_begin.f
  ad_gaia_subiteration_end.f
  ad_gaia_timestep_begin.f
  ad_gaia_timestep_end.f
  ad_telemac3d_begin.f
  ad_telemac3d_end.f
  ad_telemac3d_initialisation_begin.f
  ad_telemac3d_initialisation_end.f
  ad_telemac3d_subiteration_begin.f
  ad_telemac3d_subiteration_end.f
  ad_telemac3d_timestep_begin.f
  ad_telemac3d_timestep_end.f
  ad_tomawac_begin.f
  ad_tomawac_end.f
  ad_tomawac_initialisation_begin.f
  ad_tomawac_initialisation_end.f
  ad_tomawac_timestep_begin.f
  ad_tomawac_timestep_end.f
)

target_link_libraries(ad_telemac3d PUBLIC special)