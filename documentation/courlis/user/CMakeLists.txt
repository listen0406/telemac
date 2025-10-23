add_latex_document(courlis_user.tex
  INPUTS
  ../../data/TelemacDoc.cls
  ../../data/TelemacDocMathematicalShortcut.tex
  latex/apdx_formulae.tex
  latex/calculation_run.tex
  latex/general_setup.tex
  latex/inputs.tex
  latex/introduction.tex
  latex/numerical_parameters.tex
  latex/outputs.tex
  latex/physical_parameters.tex
  latex/post_treatment.tex
  latex/pre_treatment.tex
  latex/prof_evol.tex
  latex/theoretical_aspects.tex
  ../../../examples/courlis/lefort/depot_lefort_sarap.xcas
  ../../../examples/courlis/lefort/depot_lefort_courlis_sarap.cas
  ../../../examples/courlis/Garonne/hydro_courlis.cas
  IMAGE_DIRS ../../data graphics
  BIBFILES ../../data/biblio.bib latex/courlis_user_guide.bib
  DEPENDS
)
