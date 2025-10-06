#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief display configuration information
"""
import os
import sys
from argparse import ArgumentParser, Namespace
from pathlib import Path

from configuration.cfg import Config
from utils.exceptions import TelemacException
from utils.messages import git_banner, git_branch

CFGS = Config()

"""
     Contains the system configuration.
     By default the name is systel.cfg stored in the build diretory.
"""
def add_config_argument(parser):
    """
    Adding to a parser the option for configuration

    @param parser (ArgumentParser) Parser to update

    @return (ArgumentParser) The updated parser
    """

    parser.add_argument(
        "-f",
        "--configfile",
        metavar="config file",
        dest="config_file",
        default="",
        help="specify the configuration file, default is systel.cfg",
    )
    parser.add_argument(
        "-r",
        "--rootdir",
        metavar="TELEMAC root",
        dest="root_dir",
        default="",
        help="specify the root, default is taken from config file",
    )
    parser.add_argument(
        "-d",
        "--builddir",
        metavar="TELEMAC build",
        dest="build_dir",
        default="",
        help="specify the build directory, default is guessed from the " \
             "environment",
    )

    return parser


def update_config(
    options=Namespace(root_dir="", build_dir="", config_file="")
):
    """
    Update the configuration from environment, arguments...
    """
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The path to the root relates to the script launched, which implies
    # that the user environment knows which to run
    # (this script is stored under <root>/scripts/python3)

    root_dir = ""
    build_dir = ""
    cfg_file = ""

    # Set the root directory if needed
    if options.root_dir != "" or CFGS.get_root() == "":
        root_dir = os.environ.get("HOMETEL", options.root_dir)
        if not root_dir:
            # Guess root_dir from the script path
            script_dir = os.path.dirname(os.path.realpath(__file__))
            root_dir = os.path.dirname(os.path.dirname(script_dir))
        if not os.path.exists(root_dir):
            raise TelemacException(f"Could not find {root_dir}")

    # Set the build directory if needed
    if options.build_dir != "" or CFGS.get_build() == "":
        build_dir = os.environ.get("BUILD_DIR", options.build_dir)
        if not build_dir:
            # Check for a 'bin' directory directly under the root directory
            if os.path.exists(os.path.join(root_dir, "bin")):
                build_dir = root_dir
            else:
                # Guess the build directory depending on the compiler, git branch
                # and build configuration
                compiler = os.environ.get("FC", "gfortran")
                branch = git_branch(root_dir)
                config = os.environ.get("BUILD_RYPE".lower(), "release")
                if branch:
                    build_dir = os.path.join(
                        root_dir, "builds", f"{compiler}_{branch}_{config}"
                    )
                else:
                    build_dir = os.path.join(
                        root_dir, "builds", f"{compiler}_{config}"
                    )
        if not os.path.exists(build_dir):
            raise TelemacException(f"Could not find {build_dir}")

        # Choose the library directory based on OS
        subdir = "bin" if sys.platform.startswith("win") else "lib"
        target = str(Path(build_dir, subdir))

        # Add to sys.path for Python imports
        if target not in sys.path:
            sys.path.insert(0, target)

        # On Windows, also add DLL directory
        if sys.platform.startswith("win"):
            os.add_dll_directory(target)

    # Set the user configuration file if it has changed
    if options.config_file != "" or CFGS.cfg_file == "":
        cfg_file = os.environ.get("SYSTELCFG", options.config_file)
        if not cfg_file:
            # Guess systel.cfg path from build_dir
            cfg_file = os.path.join(build_dir, "systel.cfg")

    CFGS.parse_cfg_file(cfg_file, root_dir, build_dir)


def main():
    """
        function to display configuration information
    """
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading configuration\n' + 72 * '~' + '\n')
    parser = ArgumentParser(
        description=('''\n
Load configuration:\n
1. Check if your system points to a valid configuration file
2. Parse your configuration file and display the root and build directory,
 as well as the modules that have been built
          '''))

    parser = add_config_argument(parser)

    options = parser.parse_args()

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    update_config(options)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ banners ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    git_banner(CFGS.get_root(), version=CFGS.get_version())

    CFGS.compute_modules_info()

    CFGS.light_dump()

    print('\n\n' + '~' * 72 + '\n')
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')
    return 0


if __name__ == "__main__":
    sys.exit(main())
