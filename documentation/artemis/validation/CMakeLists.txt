latex_get_output_path(output_dir)

# Generate the CASELIST file
set(caselist "${output_dir}/latex/CASELIST.tex")
file(REMOVE ${caselist})
file(GLOB directories "${CMAKE_SOURCE_DIR}/examples/artemis/*")
foreach(directory ${directories})
  if(EXISTS "${directory}/doc")
    get_filename_component(case ${directory} NAME)
    file(COPY "${directory}/doc"
         DESTINATION "${CMAKE_BINARY_DIR}/vnv/artemis/${case}/")
    if(EXISTS "${directory}/img")
      file(COPY "${directory}/img"
           DESTINATION "${CMAKE_BINARY_DIR}/vnv/artemis/${case}/")
    endif()
    if(NOT VALIDATION_CASES OR ${case} IN_LIST VALIDATION_CASES)
      file(APPEND ${caselist}
"\\subimport\{${CMAKE_BINARY_DIR}/vnv/artemis/${case}/doc\}\{${case}\}
\\clearpage
\n"
      )
    endif()
  endif()
endforeach()

add_latex_document(artemis_validation.tex
  INPUTS
  ../../data/TelemacDoc.cls
  IMAGE_DIRS ../../data
  BIBFILES ../../data/biblio.bib
  DEPENDS ${caselist}
)
