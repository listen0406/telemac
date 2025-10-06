# Project information
set(DOXYGEN_PROJECT_NAME "TELEMAC Python scripts")
set(DOXYGEN_PROJECT_NUMBER ${CMAKE_PROJECT_VERSION})

# Input configuration
set(doxygen_files "${CMAKE_SOURCE_DIR}/scripts/python3")
set(DOXYGEN_RECURSIVE "YES")

# Output directory
set(DOXYGEN_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}")

# Python-specific file patterns
set(DOXYGEN_EXTENSION_MAPPING "")
set(DOXYGEN_FILE_PATTERNS "*.py")

# Python filter configuration
set(DOXYGEN_FILTER_PATTERNS "*.py=doxypypy -a -c")

# Extract all entities
set(DOXYGEN_EXTRACT_ALL "YES")
set(DOXYGEN_EXTRACT_PRIVATE "YES")
set(DOXYGEN_EXTRACT_STATIC "YES")

# Path configuration
set(DOXYGEN_FULL_PATH_NAMES "NO")
set(DOXYGEN_STRIP_FROM_PATH "/Applications/")

# Tab size for Python (typically 4, but using 2 as per original)
set(DOXYGEN_TAB_SIZE "2")

# Case sensitivity
set(DOXYGEN_CASE_SENSE_NAMES "NO")

# Warning configuration
set(DOXYGEN_WARN_FORMAT "\$file:\$line: \$text")
set(DOXYGEN_WARN_LOGFILE "${CMAKE_CURRENT_BINARY_DIR}/Doxygen_warning.log")

# HTML output configuration
set(DOXYGEN_HTML_DYNAMIC_SECTIONS "YES")

# Source browsing
set(DOXYGEN_SOURCE_BROWSER "YES")
set(DOXYGEN_INLINE_SOURCES "YES")
set(DOXYGEN_REFERENCES_RELATION "YES")

# Tree view
set(DOXYGEN_GENERATE_TREEVIEW "YES")
set(DOXYGEN_TREEVIEW_WIDTH "250")

# Disable other output formats
set(DOXYGEN_GENERATE_LATEX "NO")

# Preprocessor settings
set(DOXYGEN_ENABLE_PREPROCESSING "YES")
set(DOXYGEN_PREDEFINED "BUILDING_DOCS")

# GraphViz configuration
set(DOXYGEN_HAVE_DOT "YES")
set(DOXYGEN_UML_LOOK "YES")
set(DOXYGEN_TEMPLATE_RELATIONS "YES")
set(DOXYGEN_CALL_GRAPH "YES")
set(DOXYGEN_CALLER_GRAPH "YES")
set(DOXYGEN_DOT_FONTNAME "FreeSans")
set(DOXYGEN_DOT_IMAGE_FORMAT "png")
set(DOXYGEN_DOT_GRAPH_MAX_NODES "50")
set(DOXYGEN_MAX_DOT_GRAPH_DEPTH "1000")
set(DOXYGEN_HIDE_UNDOC_RELATIONS "YES")

# Special lists configuration
set(DOXYGEN_GENERATE_TESTLIST "YES")
set(DOXYGEN_GENERATE_BUGLIST "YES")
set(DOXYGEN_GENERATE_DEPRECATEDLIST "YES")

# Formula font size
set(DOXYGEN_FORMULA_FONTSIZE "12")

# Brief description configuration
set(DOXYGEN_ABBREVIATE_BRIEF "The \$name class;The \$name widget;The \$name file;is;provides;specifies;contains;represents;a;an;the")

# Custom styling files
set(DOXYGEN_IMAGE_PATH "")

# Custom layout filem footer and stylesheet
set(DOXYGEN_LAYOUT_FILE "")
set(DOXYGEN_HTML_FOOTER "")
set(DOXYGEN_HTML_STYLESHEET "")
# Create Python Doxygen target
doxygen_add_docs(
  doxypydocs
  ${doxygen_files}
  WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}
)
