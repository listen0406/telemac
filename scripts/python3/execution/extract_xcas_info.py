""" @brief Extract input files from MASCARET xcas 
    and generate a list txt file for process.py
"""

import xml.etree.ElementTree as ET
import os
import shutil

def find_xml_value(root, pathnode):
    """
    @brief Searches for the key value in the specified pathnode 
           and returns the corresponding element.
    
    The logic is as follows:
    > This function traverses the XML tree starting from the root element, 
        looking for the specified child elements based on the provided path. 
         - If an empty tag is encountered in the path, it will be skipped. 
         - If an exception occurs during the search, a ValueError will be raised, 
            providing detailed error information.
    
    @param root (Element): The root element of the XML tree.
    @param pathnode (string): A path string, with elements separated by slashes (/), 
         used to specify which element to find.
    @return elem (Element): The found XML element; raises an exception if not found.
    @raises ValueError: Raised if the specified element cannot be found in the path.
    """
    elem = root
    path_list = pathnode.split("/")
    for i, tag in enumerate(path_list):
        # skip empty tag
        if tag.strip() == "":
            continue
        # find tag one by one
        try:
            elem = elem.find(tag)
        except:
            raise ValueError(
                f"can't find {'->'.join(item for item in path_list[:i])}"
            )
    return elem


def extract_mct_files_to_txt(xml_file, output_file):
    """
    @brief Extracts specific file names from an XML file and writes them to a text file.
    
    The logic is as follows:
    > This function parses the given XML file, retrieves certain parameters 
         based on predefined paths, and writes the corresponding file names to 
         the specified output text file. 
    > It handles different file types and modifies their extensions as necessary.
    
    @param xml_file (string): The path to the input XML file from which to extract file names.
    @param output_file (string): The path to the output text file where 
         the extracted file names will be written.
    """
    tree = ET.parse(xml_file)
    root = tree.getroot()
    pathnode_list = {
        "xcas":    "parametresCas/parametresGeneraux/fichMotsCles",
        "geo":     "parametresCas/parametresGeometrieReseau/geometrie/fichier",
        "loi":     "parametresCas/parametresLoisHydrauliques/lois",
        "lig":     "parametresCas/parametresConditionsInitiales/ligneEau/fichLigEau",
        "res":     "parametresCas/parametresImpressionResultats/resultats/fichResultat",
        "listing": "parametresCas/parametresImpressionResultats/listing/fichListing"
    }
    MCT_files = {}
    # Iterate through the predefined paths and extract file names
    for MCT_filetype in pathnode_list:
        pathnode = pathnode_list[MCT_filetype]
        if MCT_filetype != "loi":
            # ~~> For non-"loi" types, directly extract the text value
            MCT_files[MCT_filetype] = [find_xml_value(root, pathnode).text]
        else:
            # ~~> For "loi" type, handle multiple entries
            loi_list = []
            elem_loi = find_xml_value(root, pathnode)
            for loi in elem_loi:
                loi = loi.find('donnees')
                loifile = loi.find('fichier').text
                loi_list.append(loifile)
            MCT_files[MCT_filetype] = loi_list

    # Write the extracted file names to the output text file
    with open(output_file, 'w') as fw:
        for MCT_filetype in MCT_files:
            for file in MCT_files[MCT_filetype]:
                if os.path.splitext(file)[1] in [".opt", ".rub"]:
                    file = file[:-4] + '.res'
                elif os.path.splitext(file)[1] == ".lis":
                    file = file[:-4] + '.listing'
                fw.write(file + '\n')

    return MCT_files

def copy_mct_files_to_folder(mct_files_dict, source_dir, target_dir):
    """
    @brief Copies all MCT files listed in the dictionary to a target folder.
    
    @param mct_files_dict (dict): Dictionary containing file lists (output from extract_mct_files_to_txt)
    @param source_dir (string): Directory where the source files are located
    @param target_dir (string): Target directory where files should be copied
    """
    
    copied_files = []
    
    # Iterate through all file types in the dictionary
    for file_type, file_list in mct_files_dict.items():
        for filename in file_list:
            # Build full source and target paths
            source_path = os.path.join(source_dir, filename)
            target_path = os.path.join(target_dir, filename)

            # Skip result and listing files
            skip_filetypes = [".opt", ".rub", ".lis"]
            if os.path.splitext(filename)[1] in skip_filetypes:
                continue
            
            try:
                # Copy the file
                shutil.copy2(source_path, target_path)
                copied_files.append(filename)
                print('         copying: ' + os.path.basename(filename) + \
                      ' -> ' + target_dir)
            except FileNotFoundError:
                print(f"Warning: File not found - {source_path}")
            except Exception as e:
                print(f"Error copying {filename}: {str(e)}")
    
    return 