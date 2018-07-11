r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief Function for validation of the Python API
"""
from os import path, environ
from utils.files import getFileContent
from execution.parserKeywords import scanDICO, scanCAS, getKeyWord, readCAS
###############################################################################
KEY_RES = {'telemac2d':'RESULTS FILE',
           'telemac3d':'3D RESULT FILE',
           'tomawac':'2D RESULTS FILE',
           'artemis':'RESULTS FILE'}
###############################################################################
def get_result_file_name(module, cas_file):
    """
       Returns the name of the result file for a given case.

       @param module	name of the telemac module
       @param cas_file	name of the telemac steering file
    """
    dico_file = path.join(environ['HOMETEL'], 'sources', module, module+'.dico')
    frgb, dico = scanDICO(dico_file)
    cas = readCAS(scanCAS(getFileContent(cas_file)), dico, frgb)
    value, _ = getKeyWord(KEY_RES[module], cas, dico, frgb)
    res_file = value[0].strip("'")
    return res_file

