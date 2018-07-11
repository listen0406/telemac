r"""@author Christophe Coulet


    @note ...

         _,^>,_                ARTELIA
     ,</    -._`              6 rue de Lorraine
  <%/          `*>            38130 Echirolles
                                 France
A  R  T  E  L  I  A        www.arteliagroup.com


    @history 27/06/2017 -- Christophe Coulet:
            Creation of parser of XCAS file
            Return the list of Mascaret Input File

    @history 20/07/2017 -- Christophe Coulet:
            Rename the parser which become parserMascaret
            Adding capabilities to read Opthyca and Rubens results


    @brief
"""
from __future__ import print_function
# _____             ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import xml.etree.ElementTree as ET
# ~~> dependencies towards other pytel/modules


def scan_xcas(fle):
    """
    @brief : read the xml file to extract the list of input file
    :param fle: xcas file of mascaret computation
    :return: list of file needed for computation
    """
    inputfile = []
    tree = ET.parse(fle)
    root = tree.getroot()
    root2 = root[0]

    # looking for geometry
    inputfile.append(root2.find('parametresGeometrieReseau')\
                                 .find('geometrie')\
                                 .find('fichier').text)

    # looking for laws
    lois = root2.find('parametresLoisHydrauliques').find('lois')
    for loi in lois:
        inputfile.append(loi.find('donnees').find('fichier').text)

    #looking for initial conditions
    linits = root2.find('parametresConditionsInitiales').find('ligneEau')
    if linits.find('LigEauInit').text == 'true':
        inputfile.append(linits.find('fichLigEau').text)

    #looking for "casier"
    if root2.find('parametresCasier') is not None:
        inputfile.append((root2.find('parametresCasier')\
                                     .find('fichierGeomCasiers').text))

    return inputfile


