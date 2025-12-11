if(WIN32)
  add_library(user_lib_injector SHARED user_lib_injector.c dllmain.c)
  target_link_libraries(user_lib_injector PRIVATE shlwapi)
endif()
