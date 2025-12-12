cmake_minimum_required(VERSION 3.18 FATAL_ERROR)

project(
  TELEMAC-MASCARET
  VERSION 9.0.0
  LANGUAGES Fortran C
)

# Additional compiler flags
if(CMAKE_Fortran_COMPILER_ID MATCHES "GNU")
  set(CMAKE_Fortran_FLAGS "${CMAKE_Fortran_FLAGS} -fconvert=big-endian")
  set(CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -Wall -fcheck=all -fbacktrace -fbounds-check -finit-integer=-1 -finit-real=nan -ffpe-trap=invalid,zero,overflow")
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
  set(CMAKE_Fortran_FLAGS "${CMAKE_Fortran_FLAGS} -convert big_endian")
  set(CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -debug all -check all -traceback")
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "NAG")
  set(CMAKE_Fortran_FLAGS "${CMAKE_Fortran_FLAGS} -kind=byte -convert=BIG_ENDIAN -quiet -w=obs")
  set(CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -g -gline -C=alias -C=array -C=bits -C=dangling -C=do -C=intovf -C=present -C=pointer -C=recursion")
  if(CMAKE_VERSION LESS "3.30")
    # No optimization flags are set by CMake < 3.30 for the NAG Fortran compiler, so do it here
    set(CMAKE_Fortran_FLAGS_DEBUG "${CMAKE_Fortran_FLAGS_DEBUG} -g")
    set(CMAKE_Fortran_FLAGS_MINSIZEREL "${CMAKE_Fortran_FLAGS_MINSIZEREL} -O2 -DNDEBUG")
    set(CMAKE_Fortran_FLAGS_RELEASE "${CMAKE_Fortran_FLAGS_RELEASE} -O4 -DNDEBUG")
    set(CMAKE_Fortran_FLAGS_RELWITHDEBINFO "${CMAKE_Fortran_FLAGS_RELWITHDEBINFO} -O2 -g -DNDEBUG")
  endif()
endif()

# Set default build type to Release
if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "Choose the type of build" FORCE)
endif()

# Build all libraries with position independent code
set(CMAKE_POSITION_INDEPENDENT_CODE ON)

# Dependencies management
list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_LIST_DIR}/cmake)

# Specify the output directories for all binaries and libraries
if (WIN32)
  set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin)
else()
  set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)
endif()
set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin)

# Specify Fortran modules output directory
set(CMAKE_Fortran_MODULE_DIRECTORY "${CMAKE_BINARY_DIR}/modules")

# Fix for NAG Fortran when using modules from their output directory
if(CMAKE_Fortran_COMPILER_ID MATCHES "NAG" AND CMAKE_VERSION VERSION_LESS "3.20")
  add_compile_options("$<$<COMPILE_LANGUAGE:Fortran>:-I${CMAKE_Fortran_MODULE_DIRECTORY}>")
endif()

# Export compile commands (needed to compile User FORTRAN files)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

option(USE_MPI "Enable parallelism" OFF)
if(USE_MPI)
  find_package(MPI COMPONENTS Fortran REQUIRED)
  find_package(METIS REQUIRED)
endif()

option(USE_MED "Enable MED file format support" OFF)
if(USE_MED)
  find_package(MED 4.1 REQUIRED)
endif()

option(USE_MUMPS "Enable MUMPS support" OFF)
if(USE_MUMPS)
  if(NOT USE_MPI)
    message(WARNING "MUMPS support has been disabled because it requires MPI to be enabled.")
    set(USE_MUMPS OFF CACHE BOOL "MUMPS support disabled because MPI is not enabled" FORCE)
  else()
    find_package(MUMPS 4.1 REQUIRED)
  endif()
endif()

option(USE_AED2 "Enable AED2 support" OFF)
if(CMAKE_Fortran_COMPILER_ID MATCHES "NAG")
  if(USE_AED2)
    message(WARNING "AED2 support is disabled because it is not compatible with the NAG Fortran compiler.")
    set(USE_AED2 OFF CACHE BOOL "AED2 support disabled for NAG compiler" FORCE)
  endif()
endif()
if(USE_AED2)
  find_package(AED2 1.1.0 EXACT REQUIRED)
endif()

option(USE_GOTM "Enable GOTM support" OFF)
if(USE_GOTM)
  find_package(GOTM 5.3.0 REQUIRED COMPONENTS turbulence util)
endif()

option(BUILD_TELAPY "Build TelApy Python extension module" OFF)
option(BUILD_HERMES_WRAPPING "Build HERMES Python extension module" OFF)

if(BUILD_TELAPY OR BUILD_HERMES_WRAPPING)
  # Grab Python, 3.8 or newer
  find_package(Python 3.8 REQUIRED
    COMPONENTS Interpreter Development.Module NumPy)

  # Grab the variables from a local Python installation
  execute_process(
    COMMAND "${Python_EXECUTABLE}"
    -c "import numpy.f2py; print(numpy.f2py.get_include())"
    OUTPUT_VARIABLE F2PY_INCLUDE_DIR
    OUTPUT_STRIP_TRAILING_WHITESPACE
  )
  execute_process(
    COMMAND "${Python_EXECUTABLE}"
    -c "import numpy.f2py; print(numpy.get_include())"
    OUTPUT_VARIABLE NUMPY_INCLUDE_DIR
    OUTPUT_STRIP_TRAILING_WHITESPACE
  )

  # Normalize paths to CMake path style
  if(WIN32)
    string(REPLACE "\\" "/" F2PY_INCLUDE_DIR ${F2PY_INCLUDE_DIR})
  endif()
  if(WIN32)
    string(REPLACE "\\" "/" NUMPY_INCLUDE_DIR ${NUMPY_INCLUDE_DIR})
  endif()
endif()

add_subdirectory(sources)

# LaTeX documentation
option(BUILD_DOC "Build LaTeX dfocumentation" OFF)
option(VALIDATION_CASES "List of cases to include in the validation documentation" "")
if(BUILD_DOC)
  find_package(LATEX REQUIRED COMPONENTS BIBTEX PDFLATEX)
  include(${CMAKE_CURRENT_LIST_DIR}/cmake/UseLATEX.cmake)
  add_subdirectory(documentation)
endif()

# Doxygen documentation for Fortran sources
option(BUILD_DOXYDOC "Build Doxygen documentation" OFF)
if(BUILD_DOXYDOC)
  find_package(Doxygen REQUIRED dot)
  add_subdirectory(documentation/doxydocs)
endif()

# Doxygen documentation for Python scrips
option(BUILD_DOXYPYDOC "Build Doxygen documentation for Python scripts" OFF)
if(BUILD_DOXYPYDOC)
  find_package(Doxygen REQUIRED dot)
  # Grab Python, 3.8 or newer, with doypypy
  find_package(Python 3.8 REQUIRED COMPONENTS Interpreter)
    execute_process(
    COMMAND ${Python_EXECUTABLE} -c "import doxypypy"
    RESULT_VARIABLE doxypypy_found
    OUTPUT_QUIET
    ERROR_QUIET
  )
  if(NOT doxypypy_found EQUAL 0)
    message(FATAL_ERROR "doxypypy is required to build the Doxygen documentation for Python.")
  endif()

  add_subdirectory(documentation/doxypydocs)
endif()

# Post-build event to generate build commands for User Fortran files
if("${CMAKE_GENERATOR}" MATCHES "Makefile")
  if (NOT Python_FOUND)
    find_package(Python 3.8 REQUIRED COMPONENTS Interpreter)
  endif()

  # Get compiler name
  get_filename_component(COMPILER_NAME ${CMAKE_Fortran_COMPILER} NAME)

  add_custom_command(
    OUTPUT build_commands.json
    COMMAND "${Python_EXECUTABLE}"
    ${CMAKE_SOURCE_DIR}/scripts/python3/build/generate_build_commands.py
    ${CMAKE_BINARY_DIR} ${COMPILER_NAME}
    DEPENDS ${CMAKE_BINARY_DIR}/compile_commands.json
    WORKING_DIRECTORY ${CMAKE_BINARY_DIR}
  )

  add_custom_target(
    build_commands ALL
    DEPENDS build_commands.json
  )
else()
  message(WARNING "The ${CMAKE_GENERATOR} CMake generator does not support "
                  "the automatic creation of User Fortran build commands. In "
                  "order to produce them properly, you will need to use CMake "
                  "with a Makefile generator.")
endif()

# Configure systel.cfg
if(NOT TELEMAC_LANGUAGE)
  set(TELEMAC_LANGUAGE "2")
endif()

# Legacy: "system" here means all the modules.
set(TELEMAC_MODULES "system")

## Set TELEMAC version
find_package(Git QUIET)
if(Git_FOUND)
  execute_process(
    COMMAND ${GIT_EXECUTABLE} tag --points-at HEAD
    RESULT_VARIABLE result
    OUTPUT_VARIABLE GIT_TAG
    OUTPUT_STRIP_TRAILING_WHITESPACE
    ERROR_QUIET
  )

  if(result EQUAL 0)
    if(GIT_TAG)
      set(TELEMAC_VERSION GIT_TAG)
    else()
      # Get current branch name
      execute_process(
        COMMAND ${GIT_EXECUTABLE} rev-parse --abbrev-ref HEAD
        RESULT_VARIABLE result
        OUTPUT_VARIABLE branch
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
      )
      # Get current commit hash
      execute_process(
        COMMAND ${GIT_EXECUTABLE} rev-parse --short HEAD
        RESULT_VARIABLE result
        OUTPUT_VARIABLE commit_hash
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
      )
      # Get working copy state
      execute_process(
        COMMAND ${GIT_EXECUTABLE} diff-index --name-status --exit-code HEAD
        RESULT_VARIABLE result
        OUTPUT_VARIABLE changes
        OUTPUT_STRIP_TRAILING_WHITESPACE
        ERROR_QUIET
      )
      if (NOT changes STREQUAL "")
        set(state "-dirty")
      endif()
      set(TELEMAC_VERSION ${branch}-${commit_hash}${state})
    endif()
  endif()
endif()

if(NOT TELEMAC_VERSION)
  set(TELEMAC_VERSION ${CMAKE_PROJECT_VERSION})
endif()

if(NOT ARCHIVE_EXTENSION)
  if(WIN32)
    set(ARCHIVE_EXTENSION ".zip")
  else()
    set(ARCHIVE_EXTENSION ".gztar")
  endif()
endif()

set(DOXYGEN_COMMAND "doxygen")

if(MPI_FOUND)
  set(MPI_COMMAND "mpiexec -n <ncsize> <exename>")
endif()

# Configure systel.cfg depending on the presence of SLURM or not
find_program(SLURM_SBATCH_COMMAND sbatch DOC "Path to SLURM sbatch executable")
find_program(SLURM_SRUN_COMMAND srun DOC "Path to SLURM srun executable")
if(NOT SLURM_SRUN_COMMAND OR NOT SLURM_SBATCH_COMMAND)
  configure_file(systel.cfg.in systel.cfg)
else()
  if(DEFINED ENV{SBATCH_OPTIONS})
    string(REPLACE "," ";" SBATCH_OPTIONS_LIST "$ENV{SBATCH_OPTIONS}")
    string(REPLACE ";" "\n  [sbatch_tag] " SBATCH_OPTIONS_STR "${SBATCH_OPTIONS_LIST}")
    set(SBATCH_OPTIONS "[sbatch_tag] ${SBATCH_OPTIONS_STR}")
  else()
    set(SBATCH_OPTIONS "")
  endif()

  if(DEFINED ENV{SBATCH_ENV})
    string(REPLACE "," ";" SBATCH_ENV_LIST "$ENV{SBATCH_ENV}")
    string(REPLACE ";" "\n" SBATCH_ENV_STR "${SBATCH_ENV_LIST}")
    set(SBATCH_ENV "${SBATCH_ENV_STR}")
  else()
    set(SBATCH_ENV "")
  endif()

  configure_file(systel.slurm.cfg.in systel.cfg)
endif()

# Installation
install(FILES ${CMAKE_BINARY_DIR}/systel.cfg DESTINATION .)
install(FILES ${CMAKE_BINARY_DIR}/build_commands.json DESTINATION .)
install(DIRECTORY ${CMAKE_Fortran_MODULE_DIRECTORY} DESTINATION .)
install(DIRECTORY
  ${CMAKE_SOURCE_DIR}/scripts/python3
  DESTINATION scripts
  USE_SOURCE_PERMISSIONS
  FILES_MATCHING PATTERN "*.py"
  PATTERN "__pycache__" EXCLUDE
)
