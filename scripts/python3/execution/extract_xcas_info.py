import xml.etree.ElementTree as ET
import os
def find_xml_value(root, pathnode):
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
    # 解析XML文件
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
    
    for MCT_filetype in pathnode_list:
        pathnode = pathnode_list[MCT_filetype]
        if MCT_filetype != "loi":
            MCT_files[MCT_filetype] = [find_xml_value(root, pathnode).text]
        else:
            loi_list = []
            elem_loi = find_xml_value(root, pathnode)
            for loi in elem_loi:
                loi = loi.find('donnees')
                loifile = loi.find('fichier').text
                loi_list.append(loifile)
            MCT_files[MCT_filetype] = loi_list
    with open(output_file, 'w') as fw:
        for MCT_filetype in MCT_files:
            for file in MCT_files[MCT_filetype]:
                if os.path.splitext(file)[1] in [".opt", ".rub"]:
                    file = file[:-4] + '.res'
                elif os.path.splitext(file)[1] == ".lis":
                    file = file[:-4] + '.listing'
                fw.write(file + '\n')
    print(MCT_files)


# 使用示例
extract_mct_files_to_txt('mascaret0.xcas', 'FichierMascaret.txt')