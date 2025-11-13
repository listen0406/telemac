"""Handle the building and loading of a User Fortran library."""

import ctypes
import json
import os
import shutil
import sys
from ctypes import wintypes

from configuration.cfg import get_config
from utils.exceptions import TelemacException
from utils.messages import Messages


class UserFortranManager:
    """Class used to handle the building and loading of a User Fortran library.

    @details On Linux and macOS systems, the built library can be either loaded
    directly, or using the OS library preloading technique. On Windows, the
    library is injected at runtime by the executable using DLL injection and
    function hooking.
    """

    def __init__(
        self,
        code_name,
        working_dir,
    ):
        """Initialize a UserFortranManager manager for a given TELEMAC
        module and a given TELEMAC build directory.

        @param code_name (str) Name of the TELEMAC module.
        @param working_dir (str) Directory where the library should be built.
        """
        self._code_name = code_name

        build_dir = get_config().get_build()

        # Load the build commands file
        build_commands_file = os.path.join(build_dir, "build_commands.json")
        if not os.path.exists(build_commands_file):
            raise TelemacException(
                "\nNot able to find the build commands file: "
                f"{build_commands_file} \n"
                "\n ...you might need to rebuild TELEMAC"
            )
        with open(build_commands_file, "r") as f:
            self._build_commands = json.load(f)

        # Set the User Fortran library path
        lib_file = self._build_commands[self._code_name]["output_file"].replace(
            "<libname>", "user_fortran"
        )
        self._lib_path = os.path.join(working_dir, lib_file)
        if sys.platform == "win32":
            lib_path = os.path.join(
                build_dir, "bin", "libuser_lib_injector.dll"
            )
            self._injector = ctypes.WinDLL(lib_path)
            self._injector.InjectUserLibrary.argtypes = [wintypes.LPCWSTR]
            self._injector.InjectUserLibrary.restype = wintypes.BOOL

    def load_library(self):
        """Load the User Fortran library."""
        if not os.path.exists(self._lib_path):
            return

        if sys.platform == "win32":
            self._injector.InjectUserLibrary(self._lib_path)
        else:
            ctypes.cdll.LoadLibrary(self._lib_path)

    def preload_library(self):
        """Activate the User Fortran library using the OS preloading mechanism.

        @note Not effective on Windows.
        """
        if not os.path.exists(self._lib_path):
            return

        if sys.platform == "darwin":
            os.environ["DYLD_INSERT_LIBRARIES"] = self._lib_path
        elif sys.platform == "win32":
            # On Windows, the library is loaded by the executable
            pass
        else:
            # Assume that we are running on Linux or another Unix-like OS
            os.environ["LD_PRELOAD"] = self._lib_path

    def reset_preloading(self):
        """Deactivate the User Fortran library preloading.

        @note Not effective on Windows.
        """
        if sys.platform == "darwin":
            os.environ["DYLD_INSERT_LIBRARIES"] = ""
        elif sys.platform == "win32":
            # No effect
            pass
        else:
            # Assume that we are running on Linux or another Unix-like OS
            os.environ["LD_PRELOAD"] = ""

    def build_library(self, input_files):
        """Build a User Fortran library from given Fortran source file(s).

        @note If the User Fortran library already exists and the User Fortran
        sources have not been modified, then the library remains valid and is
        not rebuilt.

        @note Any type of Fortran source is possible, provided that at least
        one TELEMAC Fortran function or subroutine is replaced.

        @param input_files (str) A User Fortran directory or single file
        """
        config = get_config()

        # Exception error, if any
        mes = Messages(size=10)

        # Get object files suffix
        obj_sfx = self._build_commands[self._code_name]["object_suffix"]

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
            obj_cmd = self._build_commands[self._code_name]["compile"]
            # Replace the '[build]' tag with the actual build directory
            obj_cmd = obj_cmd.replace(
                "[build]", os.path.normpath(config.get_build())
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

        # Check that the library needs to be rebuilt
        if os.path.exists(self._lib_path):
            lib_mtime = os.path.getmtime(self._lib_path)
            rebuild = False
            for obj in object_files:
                obj_mtime = os.path.getmtime(obj)
                if obj_mtime > lib_mtime:
                    rebuild = True
                    break
        else:
            rebuild = True

        # Exit if the library already exists and does not need to be rebuilt
        if not rebuild:
            # Move out of the User Fortran directory
            os.chdir(curdir)
            return

        # Retrieve the command line to link the User Fortran library
        link_cmd = self._build_commands[self._code_name]["link"]
        # Replace the '[build]' tag with the actual build directory
        link_cmd = link_cmd.replace(
            "[build]", os.path.normpath(config.get_build())
        )
        link_cmd = link_cmd.replace("<objs>", " ".join(object_files)).replace(
            "<libname>", "user_fortran"
        )
        tail, code = mes.run_cmd(link_cmd, False)
        if code != 0:
            raise TelemacException(
                f"Could not link your library (runcode={code}).\n"
                f"        {tail}"
            )
        lib_file = os.path.basename(self._lib_path)
        print(f"         created: {lib_file}")

        # Move the generated file to the output directory
        if os.path.exists(lib_file):
            shutil.move(lib_file, self._lib_path)

        # Move out of the User Fortran directory
        os.chdir(curdir)
