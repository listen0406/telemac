"""Handle the building and loading of a User Fortran library."""

import ctypes
import json
import os
import re
import shutil
import sys
from ctypes import wintypes
from typing import List, Optional, Tuple

from configuration.cfg import get_config
from utils.exceptions import TelemacException
from utils.messages import Messages

PROGRAM_DECL_RE = re.compile(r"^\s*program\s+([A-Za-z_]\w*)\b", re.IGNORECASE)


class UserFortranManager:
    """
    Class used to handle the building and loading of a User Fortran library. It
    also builds a User Fortran executable if a main program is provided.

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
        """
        Initialise a User Fortran Manager for a given TELEMAC module and build
        directory.

        @param code_name (str) Name of the TELEMAC module.
        @param working_dir (str) Directory where the library should be built.
        """
        self._code_name = code_name

        config = get_config()

        # Load the build commands file
        build_commands_file = os.path.join(
            config.get_build(), "build_commands.json"
        )
        if not os.path.exists(build_commands_file):
            raise TelemacException(
                "\nNot able to find the build commands file: "
                f"{build_commands_file} \n"
                "\n ...you might need to rebuild TELEMAC"
            )
        with open(build_commands_file, "r", encoding="utf-8") as f:
            self._build_commands = json.load(f)

        build_command = self._build_commands[self._code_name]
        # Set the User Fortran library and executable output paths
        self._lib_path = os.path.join(
            working_dir, build_command["library"]["output_file"]
        )
        self._exe_path = os.path.join(
            working_dir, build_command["executable"]["output_file"]
        )

        if sys.platform == "win32":
            lib_path = config.get_module_info("user_lib_injector")["lib"]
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
        """
        Activate the User Fortran library using the OS preloading mechanism.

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
        """
        Deactivate the User Fortran library preloading.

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

    def _is_fortran_program(self, path: str) -> bool:
        """
        Check if a Fortran source file contains an explicit main program.

        @param path (str) Path to the Fortran file.

        @return True if an explicit program is detected, False otherwise.
        """
        with open(path, "r", encoding="utf-8", errors="ignore") as f:
            for line in f:
                if line.lstrip().startswith("!"):
                    continue
                if PROGRAM_DECL_RE.match(line):
                    return True
        return False

    def _get_fortran_files(self, input_files: str) -> Tuple[str, List[str]]:
        """
        Get the list of Fortran files from input.

        @param input_files (str) A User Fortran directory or single file

        @return Tuple[str, str] A tuple containg:
                                - The Fortran sources directory
                                - The list of Fortran files to compile
        """
        if os.path.isdir(input_files):
            user_files = sorted(os.listdir(input_files))
            fortran_dir = input_files
        else:
            user_files = [os.path.basename(input_files)]
            fortran_dir = os.path.dirname(input_files)
        return fortran_dir, user_files

    def _process_fortran_files(
        self, fortran_dir: str, user_files: List[str], obj_sfx: str
    ) -> Tuple[List[str], List[str], Optional[str], str]:
        """
        Process Fortran files and identify what needs to be compiled.

        @param fortran_dir (str) Directory containing Fortran files
        @param user_files (List[str]) List of user files
        @param obj_sfx (str) Object file suffix

        @return Tuple[List[str], List[str], Optional[str], str] A tuple
                containing:
                - The Fortran files to compile
                - The library object files
                - The executable object file if any
                - A Fortran program source (an empty string if none exists)
        """
        fortran_files = []
        lib_obj_files = []
        exe_obj_file = None
        program_file = ""

        for f in user_files:
            fname = os.path.join(fortran_dir, f)
            if not os.path.isfile(fname):
                continue

            stem, ext = os.path.splitext(fname)
            if ext.lower() not in [".f", ".f90"]:
                continue

            # Check if it is a Fortran main program
            is_program = self._is_fortran_program(fname)
            if is_program:
                if program_file:
                    raise TelemacException(
                        "Two main programs have been provided:\n"
                        f"{program_file}\n{fname}"
                    )
                program_file = fname

            # Check for existing object file
            obj_file = f"{stem}.{obj_sfx}"
            if self._is_object_file_valid(fname, obj_file):
                if is_program:
                    exe_obj_file = obj_file
                else:
                    lib_obj_files.append(obj_file)
                continue

            # Need to compile this file
            fortran_files.append(fname)

        return fortran_files, lib_obj_files, exe_obj_file, program_file

    def _is_object_file_valid(self, source_file: str, obj_file: str) -> bool:
        """
        Check if object file exists and is up-to-date.

        @param source_file (str) Path to source file
        @param obj_file (str) Path to object file

        @return True if object file is valid, False otherwise
        """
        if not os.path.exists(obj_file):
            return False

        src_mtime = os.path.getmtime(source_file)
        obj_mtime = os.path.getmtime(obj_file)

        if obj_mtime > src_mtime:
            return True

        # Object file is older, remove it
        os.remove(obj_file)
        return False

    def _prepare_compile_commands(self) -> Tuple[str, str]:
        """
        Prepare compilation commands by replacing build tags.

        @return Tuple[str, str] A tuple containng the compile commands for the
                                library and executable
        """
        build_path = os.path.normpath(get_config().get_build())

        lib_compile_cmd = self._build_commands[self._code_name]["library"][
            "compile"
        ]
        lib_compile_cmd = lib_compile_cmd.replace("[build]", build_path)

        exe_compile_cmd = self._build_commands[self._code_name]["executable"][
            "compile"
        ]
        exe_compile_cmd = exe_compile_cmd.replace("[build]", build_path)

        return lib_compile_cmd, exe_compile_cmd

    def _compile_fortran_file(
        self, f90: str, obj_name: str, compile_cmd: str, mes: Messages
    ) -> None:
        """
        Compile a single Fortran file.

        @param f90 (str) Path to Fortran source file
        @param obj_name (str) Name of output object file
        @param compile_cmd (str) Compilation command template
        @param mes (Messages) Messages utility for running commands
        """
        filename = os.path.basename(f90)
        print(f"         compiling: {filename}", end="")

        cmd = compile_cmd.replace("<f90name>", f90).replace(
            "<objname>", obj_name
        )
        tail, code = mes.run_cmd(cmd, False)

        if code != 0:
            raise TelemacException(
                f"Could not compile your Fortran (runcode={code}).\n"
                f"        {tail}"
            )

        print(" ... completed")

    def _compile_fortran_files(
        self, fortran_files: List[str], program_file: str, obj_sfx: str
    ) -> Tuple[List[str], Optional[str]]:
        """
        Compile all Fortran files that need compilation.

        @param fortran_files (List[str]) List of Fortran files to compile
        @param program_file (str) Path to main program file if any
        @param obj_sfx (str) Object file suffix

        @return Tuple[List[str], Optional[str]] A tuple containing:
                                            - A list of library object files
                                            - An optional executable object file
        """

        if not fortran_files:
            return [], None

        lib_compile_cmd, exe_compile_cmd = self._prepare_compile_commands()
        mes = Messages(size=10)

        lib_obj_files = []
        exe_obj_file = None

        print("  ~> Compiling Fortran files")
        for f90 in fortran_files:
            filename = os.path.basename(f90)
            obj_name = f"{os.path.splitext(filename)[0]}.{obj_sfx}"

            if f90 == program_file:
                self._compile_fortran_file(f90, obj_name, exe_compile_cmd, mes)
                exe_obj_file = obj_name
            else:
                self._compile_fortran_file(f90, obj_name, lib_compile_cmd, mes)
                lib_obj_files.append(obj_name)

        return lib_obj_files, exe_obj_file

    def _need_rebuild(self, target_path: str, obj_files: List[str]) -> bool:
        """
        Check if a target needs to be rebuilt.

        @param target_path (str) Path to the target file
        @param obj_files (List[str]) List of object files

        @return True if rebuild is needed, False otherwise
        """
        if not os.path.exists(target_path):
            return True

        target_mtime = os.path.getmtime(target_path)
        for obj_file in obj_files:
            if os.path.getmtime(obj_file) > target_mtime:
                return True

        return False

    def _link_library(self, lib_obj_files: List[str], mes: Messages) -> None:
        """
        Link the User Fortran library.

        @param lib_obj_files (List[str]) List of object files for the library
        @param mes (Messages) Messages utility for running commands
        """
        link_cmd = self._build_commands[self._code_name]["library"]["link"]
        link_cmd = link_cmd.replace(
            "[build]", os.path.normpath(get_config().get_build())
        )
        link_cmd = link_cmd.replace("<objs>", " ".join(lib_obj_files))

        tail, code = mes.run_cmd(link_cmd, False)
        if code != 0:
            raise TelemacException(
                f"Could not link your library (runcode={code}).\n"
                f"        {tail}"
            )

        lib_file = os.path.basename(self._lib_path)
        print(f"         created: {lib_file}")

        if os.path.exists(lib_file):
            shutil.move(lib_file, self._lib_path)

    def _link_executable(self, exe_obj_file: str, mes: Messages) -> None:
        """
        Link the User Fortran executable.

        @param exe_obj_file (str) Object file for the executable
        @param mes (Messages) Messages utility for running commands
        """
        link_cmd = self._build_commands[self._code_name]["executable"]["link"]
        link_cmd = link_cmd.replace(
            "[build]", os.path.normpath(get_config().get_build())
        )
        link_cmd = link_cmd.replace("<objs>", exe_obj_file)
        if os.path.exists(self._lib_path):
            link_cmd = link_cmd.replace("<user_library>", self._lib_path)
        else:
            link_cmd = link_cmd.replace("<user_library>", "")

        tail, code = mes.run_cmd(link_cmd, False)
        if code != 0:
            raise TelemacException(
                f"Could not link your executable (runcode={code}).\n"
                f"        {tail}"
            )

        exe_file = os.path.basename(self._exe_path)
        print(f"         created: {exe_file}")

        if os.path.exists(exe_file):
            shutil.move(exe_file, self._exe_path)

    def _link_binaries(
        self,
        lib_obj_files: List[str],
        exe_obj_file: Optional[str],
        program_file: str,
    ) -> None:
        """
        Perform linking operations for library and executable if needed.

        @param lib_obj_files (List[str]) List of object files for the library
        @param exe_obj_file (Optional[str]) Object file for executable
        @param program_file (str) Path to main program file if any
        """
        # Check if library needs rebuild
        rebuild_lib = lib_obj_files and self._need_rebuild(
            self._lib_path, lib_obj_files
        )

        # Check if executable needs rebuild
        rebuild_exe = (
            program_file
            and exe_obj_file
            and self._need_rebuild(self._exe_path, [exe_obj_file])
        )

        if not rebuild_lib and not rebuild_exe:
            return

        mes = Messages(size=10)

        if rebuild_lib:
            self._link_library(lib_obj_files, mes)

        if rebuild_exe:
            self._link_executable(exe_obj_file, mes)

    def build(self, input_files: str):
        """
        Build a User Fortran library from given Fortran source file(s). Also
        build a User Fortran executable if a main program is provided.

        @note If the User Fortran library already exists and the User Fortran
        sources have not been modified, then the library remains valid and is
        not rebuilt.

        @note Any type of Fortran source is possible, provided that at least
        one TELEMAC Fortran function or subroutine is replaced.

        @param input_files (str) A User Fortran directory or single file
        """
        obj_sfx = self._build_commands[self._code_name]["object_suffix"]

        # Get list of Fortran files
        fortran_dir, user_files = self._get_fortran_files(input_files)

        # Process files and identify what needs compilation
        fortran_files, lib_obj_files, exe_obj_file, program_file = (
            self._process_fortran_files(fortran_dir, user_files, obj_sfx)
        )

        if not fortran_files and not lib_obj_files and not exe_obj_file:
            return

        # Save current directory and move to working directory
        curdir = os.getcwd()
        os.chdir(fortran_dir)

        # Remove the current user Fortran library if it exists
        if os.path.exists(self._lib_path):
            os.remove(self._lib_path)

        try:
            # Compile Fortran files if needed
            new_lib_objs, new_exe_obj = self._compile_fortran_files(
                fortran_files, program_file, obj_sfx
            )
            lib_obj_files.extend(new_lib_objs)
            if new_exe_obj:
                exe_obj_file = new_exe_obj

            # Link binary files
            self._link_binaries(lib_obj_files, exe_obj_file, program_file)

        finally:
            # Always restore the original directory
            os.chdir(curdir)
