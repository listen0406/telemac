
# Project information
set(DOXYGEN_PROJECT_NAME "The TELEMAC system")
set(DOXYGEN_PROJECT_NUMBER ${CMAKE_PROJECT_VERSION})

# Input configuration
set(doxygen_files "${CMAKE_SOURCE_DIR}/sources")
set(DOXYGEN_EXCLUDE "${CMAKE_SOURCE_DIR}/sources/mascaret;${CMAKE_SOURCE_DIR}/sources/nestor;${CMAKE_SOURCE_DIR}/sources/utils/damocles/utils_cata.f")
set(DOXYGEN_RECURSIVE "YES")

# Output directory
set(DOXYGEN_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}")

# File extension mapping for Fortran
set(DOXYGEN_EXTENSION_MAPPING "f=FortranFixed;F=FortranFixed;f90=FortranFree;F90=FortranFree")
set(DOXYGEN_FILE_PATTERNS "*.f;*.f90;*.F;*.F90;*.dox")

# Fortran-specific optimization
set(DOXYGEN_OPTIMIZE_FOR_FORTRAN "YES")

# Extract all entities
set(DOXYGEN_EXTRACT_ALL "YES")
set(DOXYGEN_EXTRACT_PRIVATE "YES")

# Case sensitivity
set(DOXYGEN_CASE_SENSE_NAMES "NO")

# Warning configuration
set(DOXYGEN_WARN_FORMAT "\$file:\$line: \$text")
set(DOXYGEN_WARN_LOGFILE "${CMAKE_CURRENT_BINARY_DIR}/Doxygen_warning.log")

# HTML output configuration
set(DOXYGEN_HTML_DYNAMIC_SECTIONS "YES")

# Source browsing
set(DOXYGEN_SOURCE_BROWSER "YES")

# Disable other output formats
set(DOXYGEN_GENERATE_LATEX "NO")

# Preprocessor settings
set(DOXYGEN_ENABLE_PREPROCESSING "NO")
set(DOXYGEN_MACRO_EXPANSION "YES")
set(DOXYGEN_EXPAND_ONLY_PREDEF "YES")

# GraphViz configuration
set(DOXYGEN_HAVE_DOT "YES")
set(DOXYGEN_CALL_GRAPH "YES")
set(DOXYGEN_CALLER_GRAPH "YES")
set(DOXYGEN_DOT_IMAGE_FORMAT "svg")
set(DOXYGEN_INTERACTIVE_SVG "YES")
set(DOXYGEN_DOT_GRAPH_MAX_NODES "70")
set(DOXYGEN_MAX_DOT_GRAPH_DEPTH "3")
set(DOXYGEN_HIDE_UNDOC_RELATIONS "NO")

# Special lists configuration
set(DOXYGEN_GENERATE_TESTLIST "NO")
set(DOXYGEN_GENERATE_BUGLIST "NO")
set(DOXYGEN_GENERATE_DEPRECATEDLIST "NO")

# Brief description configuration
set(DOXYGEN_ABBREVIATE_BRIEF "The \$name class;The \$name widget;The \$name file;is;provides;specifies;contains;represents;a;an;the")

# Handle accompanying files
list(APPEND doxygen_files "${CMAKE_CURRENT_SOURCE_DIR}/TelModules.dox")

# Custom styling files
set(DOXYGEN_IMAGE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/html/images")

# Custom layout filem footer and stylesheet
set(DOXYGEN_LAYOUT_FILE "${CMAKE_CURRENT_SOURCE_DIR}/html/images/DoxygenLayout.xml")
set(DOXYGEN_HTML_FOOTER "${CMAKE_CURRENT_SOURCE_DIR}/html/images/footer.html")
set(DOXYGEN_HTML_STYLESHEET "${CMAKE_CURRENT_SOURCE_DIR}/html/images/doxygenVTK.css")

# Create Doxygen target
doxygen_add_docs(
  doxydocs
  ${doxygen_files}
)
