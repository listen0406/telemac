latex_get_output_path(output_dir)

file(WRITE
  ${output_dir}/latex/gen_ref.par
"LATEX
${CMAKE_SOURCE_DIR}/sources/mascaret/mascaret.dico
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
    ${CMAKE_SOURCE_DIR}/sources/mascaret/mascaret.dico
    ${output_dir}/latex/gen_ref.par
    homere_damocles
)

add_latex_document(courlis_reference.tex
  INPUTS
  ../../data/TelemacDoc.cls
  ../../data/TelemacDocMathematicalShortcut.tex
  DEPENDS ${output_dir}/latex/Corpus.tex
  IMAGE_DIRS ../../data
)
