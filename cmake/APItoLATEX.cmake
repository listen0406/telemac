# CMake script used to extract API variables of a given MODULE and write them in a .tex file

# Read the entire Fortran file content into a list of lines
file(READ "${API_FILE}" content)
string(REPLACE "\n" ";" lines "${content}")

# Initialize variables
set(varname "")
set(varinfo "")
set(split_line OFF)

# Initialize the output tex file
set(output_file "var_list_${MODULE}.tex")
file(WRITE "${output_file}" "
\\begin{longtable}{|p{.40\\textwidth} | p{.60\\textwidth}|}
\\hline
Variable name & Definition \\tabularnewline
\\hline
\\hline\n\n")

# Loop through each line and parse VNAME and VINFO
string(TOUPPER ${MODULE} mod)
foreach(line IN LISTS lines)
   
  # Trim whitespaces from the line
  string(STRIP "${line}" line)

  # Match and extract VNAME value
  if("${line}" MATCHES "VNAME_${mod}\\(I\\)[ \t]*=[ \t]*'(.*)'")
    set(varname "${CMAKE_MATCH_1}")
  endif()

  # Match and extract VINFO value, including multi-line concatenation handling
  if("${line}" MATCHES "VINFO_${mod}\\(I\\)[ \t]*=")
    if("${line}" MATCHES "'(.*)'")
      set(varinfo "${CMAKE_MATCH_1}")
    endif()
    if("${line}" MATCHES "&$")
      # Case where VINFO is split across lines
      set(split_line ON)
    endif()
  elseif(split_line AND "${line}" MATCHES "'(.*)'")
    set(varinfo "${varinfo}${CMAKE_MATCH_1}")
    if(NOT "${line}" MATCHES "&$")
      # Final part of a split multi-line VINFO
      set(split_line OFF)
    endif()
  endif()

  if(varname AND varinfo AND NOT split_line)
    # Escape underscores for LaTeX
    string(REPLACE "_" "\\_" varname "${varname}")
    string(REPLACE "_" "\\_" varinfo "${varinfo}")

    # Write the variable name and info to the output .tex file
    file(APPEND "${output_file}" "${varname} & ${varinfo}\\tabularnewline\n")

    # Clear variables for the next pair
    set(varname "")
    set(varinfo "")
  endif()
endforeach()

# Finalize the output file
file(APPEND "${output_file}" "\\hline
\\caption{Accessible variables through the API for ${MODULE}}
\\end{longtable}")