#!/usr/bin/env python3
"""@author TELEMAC-MASCARET CONSORTIUM

@brief Check syntax of Fortran code
"""

import re
import subprocess
import sys
from collections import OrderedDict
from os import path, walk

from configuration.cfg import get_config

INVALID_COMMENT = re.compile(r"^[^!\n0-9#\ ]")
INDENT = re.compile(r"^(\ ){6}([ ]{2})*[ ][^\ ]")
CONTINUATION = re.compile(r"^(\ ){5}[^\&\ ]")
LOWERCASE = re.compile(r"^[^!#\"'\'']*[azertyuiopqsdfghjklmnbvcxw]")
LINETOOLONG = re.compile(r"^[^!]{73,}")
INVALID_CHARACTER = re.compile(r"\t|\r")
ENCODING = re.compile(r".*charset=(?P<charset>[-a-zA-Z0-9]+)$")

REGEXS = [
    ("invalid comment", INVALID_COMMENT),
    ("indent", INDENT),
    ("continuation symbol", CONTINUATION),
    ("lower case", LOWERCASE),
    ("line too long", LINETOOLONG),
    ("invalid character", INVALID_CHARACTER),
]

IGNORES_MODULES = ["mascaret", "nestor"]


def check_regex(regex, content):
    """
    Check for invalid characters

    @params regex Regular expression to check for
    @params content Content of the file to check

    @returns list List of tuple containing the number of the line and the line
    """
    errors = []
    for iline, line in enumerate(content):
        proc = re.match(regex, line.strip("\n"))
        if proc:
            errors.append((iline, line))
    return errors


def check_encoding(ffile):
    """
    Check that there are no files with encoding that does not support UTF-8.

    This function verifies file encoding and detects Windows-style line endings.

    @warning This function only works on Linux.

    @param  ffile Name of the Fortran file to check.
    @return A tuple containing two strings:
        - First string: non-empty if the file encoding is not UTF-8, us-ascii, or en-ascii
        - Second string: non-empty if the file contains Windows (CRLF) line endings
        Both strings are empty if no encoding issues or Windows newlines are detected.
    """
    encoding = ""
    win_nl = ""
    if sys.platform.startswith("win"):
        return encoding, win_nl

    # Checking charset using file command
    cmd = f"file -i {ffile}"
    tmp = subprocess.check_output(cmd, shell=True)
    encoding = tmp.decode("utf-8")
    proc = re.match(ENCODING, encoding)
    if proc:
        charset = proc.group("charset")
        if charset in ["utf-8", "us-ascii", "en-ascii"]:
            encoding = ""

    # Checking if we have Windows newline using file
    cmd = f"file {ffile}"
    tmp = subprocess.check_output(cmd, shell=True)
    win_nl = tmp.decode("utf-8")
    if "crlf" not in win_nl.lower():
        win_nl = ""

    return encoding, win_nl


def check_file(root_dir, parent_dir, ffiles, code_errors):
    """
    Check the coding conventions for all files in a given directory.

    @param root_dir   TELEMAC root directory.
    @param parent_dir The parent directory of the files to be checked.
    @param ffiles     The list of files to be checked.
    """
    # Modules to skip
    for ignored in IGNORES_MODULES:
        if ignored in path.relpath(parent_dir, root_dir):
            return

    # Checking files
    for ffile in ffiles:
        file_path = path.join(parent_dir, ffile)
        if ffile.lower().endswith(".f"):
            encoding = "latin-1" if sys.platform.startswith("win") else "utf-8"
            try:
                with open(
                    path.join(parent_dir, ffile), encoding=encoding
                ) as myfile:
                    lines = myfile.readlines()
            except Exception as e:
                code_errors["encoding"].append(
                    f"{file_path}: could not read file - {str(e)}"
                )
                continue

            # Check regex errors
            for name, regex in REGEXS:
                errors = check_regex(regex, lines)
                for iline, line in errors:
                    code_errors[name].append(f"{file_path}:{iline}:{line}")

            encoding, win_nl = check_encoding(path.join(parent_dir, ffile))
            if encoding != "":
                code_errors["encoding"].append(encoding)
            if win_nl != "":
                code_errors["windows character"].append(win_nl)


def check_code(root_dir: str = ""):
    """Apply check of convention on Fortran files"""

    if not root_dir:
        root_dir = get_config().get_root()

    code_errors = OrderedDict()
    for name, _ in REGEXS:
        code_errors[name] = []
    code_errors["encoding"] = []
    code_errors["windows character"] = []

    # Checking source files
    print(" ~> Checking source files")
    for cur_dir, _, ffiles in walk(path.join(root_dir, "sources")):
        check_file(root_dir, cur_dir, ffiles, code_errors)

    # Checking user Fortran source files
    print(" ~> Checking user Fortran source files in examples")
    for cur_dir, _, ffiles in walk(path.join(root_dir, "examples")):
        check_file(root_dir, cur_dir, ffiles, code_errors)

    # Summary of the checks
    has_errors = False
    print("Error summary:")
    for cat, errors in code_errors.items():
        has_errors = has_errors or len(errors) > 0
        print(f" ~> {len(errors)} {cat} errors")

    # Writing the logs
    with open("check_code.log", "w") as myfile:
        for cat, errors in code_errors.items():
            if len(errors) > 0:
                myfile.write(f" ~> {cat}\n")
                for error in errors:
                    myfile.write(error)

    if has_errors:
        print()
        print("Errors were found:")
        print("See check_code.log for list of lines with errors")
    else:
        print("Check code OK")
