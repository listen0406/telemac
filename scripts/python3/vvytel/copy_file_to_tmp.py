r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief Function for validation of the Python API
"""

from os import chdir, mkdir, path, sep
from glob import glob
import shutil
from utils.files import get_file_content
from execution.parser_keywords import scan_dico, scan_cas, read_cas, \
                                     get_io_files_submit, get_key_word
###############################################################################
def copy_file_to_tmp(test_dir, tmp_dir, module, root_dir, skip_test):
    """
       Copy all the files needed by the test case into the temporary folder.

       @param test_dir	path to the test case to validate
       @param tmp_dir	path to the test case temporary folder
       @param module	Name of the module
       @param root_dir	Root directory of the installation
       @param skip_test	Test cases to skip
    """
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    if not path.exists(tmp_dir):
        mkdir(tmp_dir)
    else:
        shutil.rmtree(tmp_dir)
        mkdir(tmp_dir)
    chdir(tmp_dir)
    # Getting list on input/output files from the dictionary
    dico_file = path.join(root_dir, 'sources', module, module+'.dico')
    frgb, dico = scan_dico(dico_file)
    ifs, _ = get_io_files_submit(frgb, dico)
    # Getting list of steering file
    cas_files_path = glob(test_dir +sep+'*.cas')
    list_file = []
    for cas_file in cas_files_path:
        if path.basename(cas_file) in skip_test:
            continue
        shutil.copyfile(cas_file, path.basename(cas_file))
        cas = read_cas(scan_cas(get_file_content(cas_file)), dico, frgb)
        user_fortran = None
        # Looping on input files
        for key in ifs:
            value, _ = get_key_word(key, cas, dico, frgb)
            if value != []:
                ffile = value[0].strip("'")
                # if we have a user fortran
                if 'FORTRAN' in key:
                    if path.exists(path.join(tmp_dir, ffile)) and\
                        not path.isfile(path.join(tmp_dir, ffile)):
                        shutil.rmtree(path.join(tmp_dir, ffile))
                    user_fortran = ffile
                    if path.isfile(test_dir+sep+ffile):
                        shutil.copyfile(test_dir+sep+ffile, ffile)
                    else:
                        shutil.copytree(test_dir+sep+ffile, ffile)
                else:
                    shutil.copyfile(test_dir+sep+ffile, ffile)
        list_file.append((path.basename(cas_file), user_fortran))
    return list_file

