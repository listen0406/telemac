r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief Function for validation of the Python API
"""
from os import path, environ
from utils.files import get_file_content
from execution.parser_keywords import scan_dico, scan_cas, get_key_word, \
                                      read_cas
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
    frgb, dico = scan_dico(dico_file)
    cas = read_cas(scan_cas(get_file_content(cas_file)), dico, frgb)
    value, _ = get_key_word(KEY_RES[module], cas, dico, frgb)
    res_file = value[0].strip("'")
    return res_file

