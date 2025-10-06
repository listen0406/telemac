"""
Utility functions used by cfg.py
@note ... this work is based on a collaborative effort
of the Telemac-Mascaret consortium
"""
import glob
from os import listdir, path, walk
from pathlib import Path

from utils.exceptions import TelemacException


def get_files_validation_telemac(root):
    r"""
    Get the root of the validation directory and walk from there
    through the directory structure to identify modules with the template
    val_root|module_name|*|vnv_*

    @param root (string) root of the system to replace reference to <root>

    @return validation (dictionary) Python files of validation directory
    """
    validation = {}
    dirpath, dirnames, _ = next(walk(root))
    for ddir in dirnames:
        val = {ddir: []}
        _, _, filenames = next(walk(path.join(dirpath, ddir)))
        for fle in filenames:
            if path.splitext(fle)[0][0:4] == 'vnv_':
                val[ddir].append(fle)
        if val[ddir] != []:
            validation.update(val)

    return validation


def get_telemac_modules(build: str):
    """
    Get a map of TELEMAC modules with their respective dictionnary

    @param build (str) TELEMAC build directory to analyze

    @return modules (dict) Available TELEMAC modules with their dictionaries
    """
    modules = {}
    dico_path = path.join(build, 'dictionaries')

    if not path.exists(dico_path):
        raise TelemacException(
            f'Unable to locate TELEMAC dictionaries in {dico_path}\n'
            'Please ensute that the TELEMAC build directory is set and that '
            'modules have been built.'
        )

    # Retrieve module names from their dicionaries
    for dico_file in listdir(dico_path):
        if not dico_file.endswith('.dico'):
            continue

        module_name = Path(dico_file).stem
        dico_path = path.join(dico_path, dico_file)
        modules.update({module_name: {'dico': dico_path}})
        # Special case: add COURLIS if MASCARET is available
        if module_name == 'mascaret':
            modules.update({'courlis': {'dico': ''}})

    # NESTOR does not have a dictionary, look for its library instead
    nestor_lib = path.join(build, 'lib', '*nestor*')
    if glob.glob(nestor_lib):
        modules.update({'nestor': {'dico': ''}})

    return modules


def parse_user_modules(cfg_modules, modules):
    """
    Read the list of user defined modules for action

    @param cfg_modules (list) Module defined in configuration
    @param modules (dict) Modules information

    @return user_list (str) A user modules list
    """
    if 'system' in cfg_modules:
        return list(modules.keys())

    user_list = [mod for mod in modules if mod in cfg_modules]
    return user_list
