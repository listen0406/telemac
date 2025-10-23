latex_get_output_path(output_dir)

# Generate the variables tex files
foreach(short IN ITEMS "art" "t2d" "t3d" "wac")
  set(tex_file "${output_dir}/latex/var_list_${short}.tex")
  set(api_file "${CMAKE_SOURCE_DIR}/sources/api/api_handle_var_${short}.f90")
  add_custom_command(
    OUTPUT "${tex_file}"
    COMMAND ${CMAKE_COMMAND} -DMODULE=${short} -DAPI_FILE=${api_file} -P ${CMAKE_SOURCE_DIR}/cmake/APItoLATEX.cmake
    WORKING_DIRECTORY ${output_dir}/latex
    DEPENDS ${api_file}
    VERBATIM
  )
  list(APPEND api_texfiles ${tex_file})
endforeach()

add_latex_document(telapy_user.tex
  INPUTS
  ../../data/TelemacDoc.cls
  latex/chap1.tex
  latex/chap2.tex
  latex/chap3.tex
  latex/chap4.tex
  latex/chap5.tex
  DEPENDS ${api_texfiles}
  IMAGE_DIRS ../../data Figures graphics
  BIBFILES ../../data/biblio.bib
)
