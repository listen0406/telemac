"""Handle the building and loading of a User Fortran library."""

import json
import os
import shutil
import sys

from utils.exceptions import TelemacException
from utils.messages import Messages


class UserFortranManager:
    """Class used to handle the building and loading of a User Fortran library."""

    def __init__(
        self,
        code_name,
        build_directory,
    ):
        """Initialize a UserFortranManager manager for a given TELEMAC
        module and a given TELEMAC build directory.

        @param code_name (str) Name of the TELEMAC module.
        @param build_directory (str) Path to a TELEMAC build directory
        """
        self._code_name = code_name
        self._library_name = ""
        self._build_directory = build_directory
        self._build_commands_file = os.path.join(
            build_directory, "build_commands.json"
        )

    @property
    def library_name(self) -> str:
        """Get the User Fortran library name.

        @return (str) Full path to the User Fortran library
        """
        self._library_name

    def activate(self):
        """Activate the User Fortran library using the OS preloading mechanism.
        Not effective on Windows.
        """
        if sys.platform == "darwin":
            os.environ["DYLD_INSERT_LIBRARIES"] = self._library_name
        elif sys.platform == "win32":
            # On Windows, the library will be loaded by the executable
            pass
        else:
            # Assume that we are running on Linux or another Unix-like OS
            os.environ["LD_PRELOAD"] = self._library_name

    def deactivate(self):
        """Deactivate the User Fortran library preloading.
        Not effective on Windows.
        """
        if sys.platform == "darwin":
            os.environ["DYLD_INSERT_LIBRARIES"] = ""
        elif sys.platform == "win32":
            # No effect
            pass
        else:
            # Assume that we are running on Linux or another Unix-like OS
            os.environ["LD_PRELOAD"] = ""

    def build_library(self, input_files, working_dir):
        """Build a User Fortran library for the given TELEMAC module.

        @details The built library is loaded using the OS library preloading
        technique on Linux and macOS systems. On Windows, the library is built
        as a replacement dynamic library combing all dependent modules into
        ones, and including the user-modified code.

        @note If the User FORTRAN library exist, the User Fortran files
        have not been modified, and the system has not been rebuilt,
        then the library remains valid and is not rebuilt.

        @note Possible fortran files may or may not be associated with the
        principal code and may be files or directories.

        @param input_files (str) A User Fortran directory or single file
        @param working_dir (str) The working directory where the library will
                                 be copied.
        """
        # Exception error, if any
        mes = Messages(size=10)

        # Extract compile commands from build_commands.json
        if not os.path.exists(self._build_commands_file):
            raise TelemacException(
                "\nNot able to find the build commands file: "
                f"{self._build_commands_file} \n"
                "\n ...you might need to rebuild TELEMAC"
            )

        # Load build commands and get object files suffix
        with open(self._build_commands_file, "r") as f:
            build_commands = json.load(f)
        obj_sfx = build_commands[self._code_name]["object_suffix"]

        # Build a list of all Fortran files to build, and a list of
        # corresponding object files
        fortran_files = []
        object_files = []

        if os.path.isdir(input_files):
            user_files = sorted(os.listdir(input_files))
            fortran_dir = input_files
        else:
            user_files = [os.path.basename(input_files)]
            fortran_dir = os.path.dirname(input_files)

        for f in user_files:
            fname = os.path.join(fortran_dir, f)
            if not os.path.isfile(fname):
                continue
            stem, ext = os.path.splitext(fname)
            if ext.lower() in [".f", ".f90"]:
                # Check that a corresponding object file has been generated
                obj_file = f"{stem}.{obj_sfx}"
                if os.path.exists(obj_file):
                    src_mtime = os.path.getmtime(fname)
                    obj_mtime = os.path.getmtime(obj_file)
                    if obj_mtime > src_mtime:
                        # Source file is older, no need to recompile it
                        object_files.append(obj_file)
                        continue
                    # Object file is older, source file should be recompiled
                    os.remove(obj_file)
                # Append the Fortran file to the list
                fortran_files.append(fname)

        if not fortran_files and not object_files:
            # Nothing to do
            return

        # Save the current directory
        curdir = os.getcwd()
        # Move to the working directory where the library will be built
        os.chdir(fortran_dir)

        # Compile Fortran files if needed
        if fortran_files:
            # Retrieve the command line used to compile Fortran files
            obj_cmd = build_commands[self._code_name]["compile"]
            # Replace the '[build]' tag with the actual build directory
            obj_cmd = obj_cmd.replace(
                "[build]", os.path.normpath(self._build_directory)
            )
            print("  ~> Compiling Fortran files")
            for f90 in fortran_files:
                filename = os.path.basename(f90)
                obj_name = f"{os.path.splitext(filename)[0]}.{obj_sfx}"
                print(f"         compiling: {filename}", end="")
                tail, code = mes.run_cmd(
                    obj_cmd.replace("<f90name>", f90).replace(
                        "<objname>", obj_name
                    ),
                    False,
                )
                if code != 0:
                    raise TelemacException(
                        f"Could not compile your Fortran (runcode={code}).\n"
                        f"        {tail}"
                    )
                print(" ... completed")
                object_files.append(obj_name)

        # Set the generated library path (temporary path)
        lib_name = code_name if sys.platform == "win32" else "user_fortran"
        lib_file = build_commands[self._code_name]["output_file"].replace(
            "<libname>", lib_name
        )

        # Set the output library path (final path)
        lib_path = os.path.join(working_dir, lib_file)
        if os.path.exists(lib_path):
            # Check that the library needs to be rebuilt
            lib_mtime = os.path.getmtime(lib_path)
            rebuild = False
            for obj in object_files:
                obj_mtime = os.path.getmtime(obj)
                if obj_mtime > lib_mtime:
                    rebuild = True
                    break
        else:
            rebuild = True

        # Exit if the library already exists does not need to be rebuilt
        if not rebuild:
            self._library_name = lib_path
            # Move out of the User Fortran directory
            os.chdir(curdir)
            return

        # Retrieve the command line to link the User Fortran library
        link_cmd = build_commands[self._code_name]["link"]
        # Replace the '[build]' tag with the actual build directory
        link_cmd = link_cmd.replace(
            "[build]", os.path.normpath(self._build_directory)
        )
        link_cmd = link_cmd.replace(
            "<objs>", " ".join(object_files)
        ).replace("<libname>", lib_name)
        tail, code = mes.run_cmd(link_cmd, False)
        if code != 0:
            raise TelemacException(
                f"Could not link your library (runcode={code}).\n"
                f"        {tail}"
            )
        print("         created: " + os.path.basename(lib_file))

        # Move the generated file to the output directory
        if os.path.exists(lib_file):
            shutil.move(lib_file, lib_path)
        self._library_name = lib_path

        # Move out of the User Fortran directory
        os.chdir(curdir)
