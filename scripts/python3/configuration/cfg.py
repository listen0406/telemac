"""
Configuration management for TELEMAC.

Provides:
- Config: main configuration class
- get_config: lazy-initialized global instance accessor
- add_config_arguments: add Config arguments to ArgumentParser
"""

import configparser
import os
import re
import sys
from argparse import ArgumentParser, Namespace
from pathlib import Path
from socket import gethostname

from configuration.config_tools import (get_files_validation_telemac,
                                        get_telemac_modules,
                                        parse_user_modules)
from utils.exceptions import TelemacException
from utils.messages import git_branch


class Config:
    """
    Configuration class for a TELEMAC instance.

    Manages root directory, build directory, configuration file, and runtime
    settings.
    """

    def __init__(self):
        self.settings = {}
        self.cfg_file = ""

    def initialize(self, root_dir="", build_dir="", cfg_file=""):
        """
        Initialize the configuration by setting the root and build directories,
        and parsing the configuration file.
        """
        self.settings = {}

        # Set the root directory if needed
        if not root_dir:
            root_dir = os.environ.get("HOMETEL")
            if not root_dir:
                # Guess root_dir from the script path
                root_dir = Path(__file__).resolve().parents[3]
        if not os.path.exists(root_dir):
            raise TelemacException(
                f"Could not find TELEMAC root directory: {root_dir}"
            )

        self.settings["root"] = os.path.normpath(root_dir)

        # Set the build directory if needed
        if not build_dir:
            build_dir = os.environ.get("BUILD_DIR")
            if not build_dir:
                # Check for a 'bin' directory directly under the root directory
                if os.path.exists(os.path.join(root_dir, "bin")):
                    build_dir = root_dir
                else:
                    # Guess the build directory depending on the compiler, git branch
                    # and build configuration
                    compiler = os.environ.get("FC", "gfortran")
                    branch = git_branch(root_dir)
                    config = os.environ.get("BUILD_TYPE", "release").lower()
                    if branch:
                        build_dir = os.path.join(
                            root_dir, "builds", f"{branch}_{compiler}_{config}"
                        )
                    else:
                        build_dir = os.path.join(
                            root_dir, "builds", f"{compiler}_{config}"
                        )
        if not os.path.exists(build_dir):
            raise TelemacException(
                f"Could not find TELEMAC build directory: {build_dir}"
            )

        self.settings["build"] = os.path.normpath(build_dir)

        # Choose the library directory based on OS
        subdir = "bin" if sys.platform.startswith("win") else "lib"
        target = str(Path(build_dir, subdir))

        # Add to sys.path for Python imports
        if target not in sys.path:
            sys.path.insert(0, target)

        # On Windows, add the DLL directory to PATH and make Python aware of it
        if sys.platform.startswith("win"):
            os.environ["PATH"] = f"{target};{os.environ['PATH']}"
            if self.settings["root"] == self.settings["build"]:
                os.add_dll_directory(target)
            else:
                # Developer mode: add all PATH directories, to restore the
                # behaviour in place before Python 3.8
                for p in os.environ["PATH"].split(";"):
                    if os.path.isdir(p):
                        os.add_dll_directory(p)

        # Set the user configuration file if it has changed
        if not cfg_file:
            cfg_file = os.environ.get("SYSTELCFG")
            if not cfg_file:
                # Guess systel.cfg path from build_dir
                cfg_file = os.path.join(build_dir, "systel.cfg")

        if not os.path.exists(cfg_file):
            raise TelemacException(
                f"Could not find TELEMAC configuration file: {cfg_file}"
            )

        self.cfg_file = os.path.normpath(cfg_file)

        self._parse_cfg_file()

        self._compute_modules_info()

    def _read_cfg(self):
        """
        Read the content of the config file and store it in self.settings.
        """
        # Read the configuration file
        cfgfile = configparser.RawConfigParser()
        try:
            cfgfile.read(self.cfg_file, encoding="utf-8")
        except configparser.Error as xcpt:
            raise TelemacException(
                f"Error while reading {self.cfg_file}: {str(xcpt)}"
            )

        # All information should be located under the general section
        if "general" in cfgfile:
            self.settings.update(cfgfile.items("general"))

    def _parse_cfg_file(self):
        """
        Parse the content of a given TELEMAC configuration file.

        @param build_dir (string) Path to TELEMAC build directory.
        """
        # Parse it
        self._read_cfg()

        # Replace user keys throughout
        key_sqbrack = re.compile(r"(?P<brack>\[[\w_.-~=+]*?\])")  # ,re.I)

        key_records = []
        for cfgkey in self.settings:
            for k in re.findall(key_sqbrack, self.settings[cfgkey]):
                key_records.append(k)
        # ~~> replacing [key] by its value, if so defined
        for k in key_records:
            key = k.strip("[]")
            for cfgkey in self.settings:
                if key in self.settings:
                    self.settings[cfgkey] = self.settings[cfgkey].replace(
                        k, self.settings[key]
                    )
        # ~~> defaulting [key] to the environment, if so defined
        for cfgkey in self.settings:
            for k in re.findall(key_sqbrack, self.settings[cfgkey]):
                key = k.strip("[]")
                if key in os.environ:
                    self.settings[cfgkey] = self.settings[cfgkey].replace(
                        k, os.environ[key]
                    )
                else:
                    print(f"... Could not find special key {k} in key {cfgkey}")

        # Set val_root key if not defined
        if "val_root" not in self.settings:
            val_root = os.path.realpath(
                os.path.join(self.settings["root"], "examples")
            )
        else:
            val_root = self.settings["val_root"].replace(
                "<root>", os.path.realpath(self.settings["root"])
            )
        self.settings["val_root"] = val_root

    def get_config_key(self, key, there=False, empty=False):
        """
        Get the value of a key. Further, test if the key is there and if it is
        is empty -- Return the value

        @param key (string) key of cfg dict.
        @param there (boolean) test if the key is there
        @param empty (boolean) test if it is empty

        @return value of a key from the config cfg
        """
        # ~~ Get the root of the System ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if there and key not in self.settings:
            raise TelemacException(
                f"\nKey {key} required in configuration "
                "(or on the command line as an option) \n"
            )
        if empty and self.settings[key] == "":
            raise TelemacException(
                "\nKey {key} required non empty field "
                "(or on the command line as an option) \n"
            )
        return self.settings.get(key, "")

    def get_root(self):
        """
        Returns the root directory of the TELEMAC installation
        """
        return self.settings.get("root", "")

    def get_build(self):
        """
        Returns the build directory of the TELEMAC installation
        """
        return self.settings.get("build", "")

    def get_val_root(self):
        """
        Returns the validation directory of the TELEMAC installation
        """
        return self.settings.get("val_root", "")

    def get_version(self):
        """
        Returns the version version of the Telemac configuration if none in
        systel.cfg file will return main
        """
        return self.settings.get("version", "main")

    def get_module_info(self, module_name: str):
        """
        Return the information related to the given module if available.
        """
        return self.settings["MODULES"].get(
            module_name, {"dico": "", "exe": "", "lib": ""}
        )

    def has_mpi(self):
        """
        Returns true if the MPI execution command is set, otherwise false.
        """
        return self.settings.get("mpi_cmdexec", "") != ""

    def light_dump(self):
        """
        Light dump for a configuration
        """
        print("\n\n" + "~" * 72 + "\n")
        if "brief" in self.settings:
            print(
                "\n    +> "
                + "\n    |  ".join(self.settings["brief"].split("\n"))
                + "\n"
            )
        print("    +> root:    " + self.settings["root"])
        print("    +> build:   " + self.settings["build"])

        modules = sorted(self.settings["MODULES"].keys())
        if sys.platform.startswith("win"):
            try:
                # The user_lib_injector is not a TELEMAC module
                # per se, so don't display it here
                modules.remove("user_lib_injector")
            except ValueError:
                pass

        n_mod = len(modules)
        n_mod_per_line = 4
        str_mod = " / ".join(modules[0:n_mod_per_line]) + "\n"
        intent = "                "
        for i in range(1, n_mod // n_mod_per_line):
            tmp_mod = modules[i * n_mod_per_line : (i + 1) * n_mod_per_line]
            str_mod += intent + "  / ".join(tmp_mod) + "\n"
            last = i
        str_mod += intent + " / ".join(modules[(last + 1) * n_mod_per_line :])

        print("    +> modules: " + str_mod)

    def _compute_modules_info(self):
        """
        Deduce the actual list of TELEMAC modules which have been built and
        fill in the 'MODULES' key accordingly
        """
        root_dir = Path(self.get_root())
        build_dir = Path(self.get_build())
        # Dictionaries are searched for in '<root>/sources' in developer mode,
        # otherwise in <build_dir>/dictionaries
        if root_dir != build_dir:
            dico_dir = root_dir / "sources"
        else:
            dico_dir = build_dir / "dictionaries"
        self.settings["MODULES"] = get_telemac_modules(build_dir, dico_dir)

        # Special case for MASCARET data directory
        if "mascaret" in self.settings["MODULES"]:
            mascaret_cfg = self.settings["MODULES"]["mascaret"]
            if root_dir != build_dir:
                data_dir = root_dir / "sources" / "mascaret" / "data"
            else:
                data_dir = build_dir / "data" / "mascaret"
            mascaret_cfg["data"] = str(data_dir)

    def compute_zip_info(self):
        """
        Extract information for zipping files
        """
        self.settings["ZIPPER"] = self.get_config_key("sfx_zip", there=True)[1:]

    def compute_partel_info(self):
        """
        Get path_parallel: for parallel option
        the parallel dependent command line executables (partel, gretel, ...)
        """
        if "PARTEL" in self.settings:
            return

        self.settings["PARTEL"] = {}

        if "par_path" in self.settings:
            par_path = (
                self.settings["par_path"]
                .replace("<root>", self.get_root())
                .replace("<build>", self.get_build())
            )
            self.settings["PARTEL"]["PATH"] = par_path

        if "par_cmdexec" in self.settings:
            par_cmdexec = (
                self.settings["par_cmdexec"]
                .replace("<root>", self.get_root())
                .replace("<build>", self.get_build())
            )
            self.settings["PARTEL"]["EXEC"] = par_cmdexec

    def compute_mpi_info(self):
        """
        Get mpi options for systel
        """
        self.settings["MPI"] = {}
        mpi = self.settings["MPI"]
        if self.has_mpi():
            mpi["EXEC"] = self.settings["mpi_cmdexec"]
            if "mpi_infile" in self.settings:
                mpi["INFILE"] = self.settings["mpi_infile"]
            # /!\ defaulting on  the local hostname
            mpi["HOSTS"] = gethostname().split(".")[0]
            if "mpi_hosts" in self.settings:
                if len(self.settings["mpi_hosts"].split()) > 0:
                    mpi["HOSTS"] = self.settings["mpi_hosts"]
            mpi["HOSTFILE"] = "MPI_HOSTFILE"

    def compute_hpc_info(self):
        """
        Get hpc options from systel
        """
        self.settings["HPC"] = {}
        hpc = self.settings["HPC"]
        if "hpc_cmdexec" in self.settings:
            hpc["EXCODE"] = self.settings["hpc_cmdexec"]
            if "hpc_stdin" in self.settings:
                hpc["STDIN"] = [
                    "HPC_STDIN",
                    self.settings["hpc_stdin"].replace(r"\n", "\n"),
                ]
        if "hpc_runcode" in self.settings:
            hpc["PYCODE"] = self.settings["hpc_runcode"]
            if "hpc_stdin" in self.settings:
                hpc["STDIN"] = [
                    "HPC_STDIN",
                    self.settings["hpc_stdin"].replace(r"\n", "\n"),
                ]
        if "hpc_depend" in self.settings:
            hpc["DEPEND"] = self.settings["hpc_depend"]

    def compute_execution_info(self):
        """
        Extract all the information required for the launch and execution
        of TELEMAC based on one CAS file, for each configuration
        """
        self.compute_partel_info()

        self.compute_mpi_info()

        self.compute_hpc_info()

        self.compute_zip_info()

    def compute_compact_info(self):
        """
        Extract information for compactTELEMAC
        """
        self.compute_zip_info()

    def compute_vnv_info(self):
        """
        Extract all the information required for the validation
        of the relevant modules for each configuration
        The principal assumption is that the validation cases are
        either under:
          + val_root\\*
          + teldir\\examples\\module\\val_root\\*
        If the 'val_root' key is not in the config, the default
        path is assumed to be based on the second option
        """
        self.settings["VALIDATION"] = {}

        # Get validation: user list of module and there associated directories
        # in which 'system' means all existing modules,
        # and in which 'update' means a continuation,
        #     ignoring previously completed runs
        # and in which 'clean' means a re-run of all validation tests
        val_root = self.get_val_root()
        if not os.path.isdir(val_root):
            raise TelemacException(
                f"Could not find TELEMAC validation directory: {val_root}. \n"
                "You may need to check the 'val_root' key in your configuration file."
            )

        _, examples, _ = next(os.walk(val_root))

        user_modules = parse_user_modules(
            self.settings["modules"], self.settings["MODULES"]
        )

        # Remove python3 module if we are not in system or if no explicitely given
        if not (
            "system" in self.settings["modules"]
            or "python3" in self.settings["modules"]
        ):
            examples.remove("python3")

        # Remove modules that are not in the configuration
        for mod in list(examples):
            if mod not in user_modules and mod in self.settings["MODULES"]:
                examples.remove(mod)

        for mod in examples:
            val_dir = os.path.join(val_root, mod)
            val_mod = get_files_validation_telemac(val_dir)
            if val_mod:
                self.settings["VALIDATION"].update(
                    {mod: {"path": os.path.realpath(val_dir)}}
                )
                self.settings["VALIDATION"][mod].update(val_mod)

        self.compute_partel_info()

        self.compute_mpi_info()

        self.compute_hpc_info()

        self.compute_zip_info()

    def compute_doxy_info(self):
        """
        Extract all the information required for
        the Documentation of TELEMAC preparing for Doxygen
        """
        # Get destination doxydocs: ...
        self.get_config_key("doxydocs", there=True, empty=True)
        # Get doxygen command: ...
        self.get_config_key("cmd_doxygen", there=True, empty=True)

        # Get the user list of modules in which 'system' means all existing
        # modules
        user_modules = parse_user_modules(
            self.settings["modules"], self.settings["MODULES"]
        )
        for mod in user_modules:
            if mod not in self.settings["MODULES"]:
                raise TelemacException(
                    f"\nThe following module does not exist: {mod}\n"
                )
        for mod in user_modules:
            if mod not in self.settings["MODULES"]:
                mod_idx = self.settings["COMPILER"]["MODULES"].index(mod)
                del self.settings["COMPILER"]["MODULES"][mod_idx]

        self.compute_zip_info()


# Global configuration instance
_config: Config = None


def get_config(
    options=Namespace(root_dir="", build_dir="", config_file="")
) -> Config:
    """
    Get the global configuration instance and initialize it if needed.
    """
    global _config

    # Return a new configuration if any argument is given
    if (
        _config is None
        or options.root_dir
        or options.build_dir
        or options.config_file
    ):
        _config = Config()
        _config.initialize(
            options.root_dir, options.build_dir, options.config_file
        )
        return _config

    return _config


def add_config_arguments(parser: ArgumentParser) -> ArgumentParser:
    """
    Add Config options to a given parser.

    @param parser (ArgumentParser) The parser to update.

    @return (ArgumentParser) The updated parser.
    """

    parser.add_argument(
        "-f",
        "--configfile",
        metavar="config file",
        dest="config_file",
        default="",
        help="Specify the configuration file, default is systel.cfg",
    )
    parser.add_argument(
        "-r",
        "--rootdir",
        metavar="TELEMAC root directory",
        dest="root_dir",
        default="",
        help="Specify the root directory, default is guessed from the scripts "
        "directory location",
    )
    parser.add_argument(
        "-d",
        "--builddir",
        metavar="TELEMAC build directory",
        dest="build_dir",
        default="",
        help="Specify the build directory, default is guessed from the "
        "environment",
    )

    return parser
