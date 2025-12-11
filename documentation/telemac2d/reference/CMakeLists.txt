latex_get_output_path(output_dir)

file(WRITE
  ${output_dir}/latex/gen_ref.par
"LATEX
${CMAKE_SOURCE_DIR}/sources/telemac2d/telemac2d.dico
${output_dir}/latex/Corpus.tex
2"
)

# Generate Corpus.tex using DAMOCLES
add_custom_command(
  OUTPUT ${output_dir}/latex/Corpus.tex
  COMMAND ${CMAKE_BINARY_DIR}/bin/damocles
          < ${output_dir}/latex/gen_ref.par
          > ${output_dir}/latex/gen_ref.log
  WORKING_DIRECTORY ${output_dir}/latex
  DEPENDS
    ${CMAKE_SOURCE_DIR}/sources/telemac2d/telemac2d.dico
    ${output_dir}/latex/gen_ref.par
    homere_damocles
)

add_latex_document(telemac2d_reference.tex
  INPUTS
  ../../data/TelemacDoc.cls
  DEPENDS ${output_dir}/latex/Corpus.tex
  IMAGE_DIRS ../../data
)
