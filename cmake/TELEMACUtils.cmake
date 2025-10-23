if(__TELEMAC_UTILS_INCLUDED)
  return()
endif()
set(__TELEMAC_UTILS_INCLUDED TRUE)

# Function used to add a copy command on a given TELEMAC module
# to copy its dico file in a 'dictionaries' subfolder of CMake
# binary directory
function(add_dico_file module_name)
  add_custom_command(
    TARGET ${module_name} POST_BUILD
    COMMAND ${CMAKE_COMMAND} -E copy
            ${CMAKE_CURRENT_SOURCE_DIR}/${module_name}.dico
            ${CMAKE_BINARY_DIR}/dictionaries/${module_name}.dico
  )
  endfunction(add_dico_file)