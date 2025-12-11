"""
Utility functions used by cfg.py
@note ... this work is based on a collaborative effort
of the Telemac-Mascaret consortium
"""
import sys
from os import path, walk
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


def get_telemac_modules(build_dir: Path, dico_dir: Path):
    """
    Build a table mapping the available TELEMAC modules to their respective
    dictionaries, executables, and libraries.

    @param build_dir (Path) TELEMAC build directory to analyze
    @param dico_dir (Path)  The directrory containing module dictionaries

    @return modules (dict) A table of available TELEMAC modules
    """
    if not dico_dir.exists():
        raise TelemacException(
            f"The dictionary directory was not found: {dico_dir}\n"
        )

    # Guess the 'bin' and 'lib' directories and the executable and
    # library extensions depending on the OS
    bin_dir = build_dir / "bin"
    lib_dir = build_dir / "lib"
    lib_ext = ".so"
    exe_ext = ""
    if sys.platform.startswith("win"):
        lib_dir = bin_dir
        lib_ext = ".dll"
        exe_ext = ".exe"
    elif sys.platform.startswith("darwin"):
        lib_ext = ".dylib"

    # Get the list of dictionaries and binary files
    dico_files = list(dico_dir.rglob("*.dico"))
    bin_files = list(bin_dir.glob("*"))

    # For each library, find its corresponding module executable
    # and dictionary if any, and build the modules table
    modules = {}
    for lib in lib_dir.glob(f"*{lib_ext}"):
        # Ignore Python extension modules
        if lib.stem.startswith("_"):
            continue

        module_name = lib.stem[3:] if lib.stem.startswith("lib") else lib.stem
        module_info = {"dico": "", "exe": "", "lib": str(lib)}

        for f in bin_files:
            if f.is_file() and f.stem == module_name and f.suffix == exe_ext:
                module_info["exe"] = str(f)
                break

        for dico in dico_files:
            if dico.stem == module_name:
                module_info["dico"] = str(dico)
                break

        modules.update({module_name: module_info})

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
