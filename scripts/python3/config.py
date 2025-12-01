#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief Display TELEMAC configuration information.
"""
import sys
from argparse import ArgumentParser

from configuration.cfg import add_config_arguments, get_config
from utils.messages import git_banner


def main():
    """
        function to display configuration information
    """
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading configuration\n' + 72 * '~' + '\n')
    parser = ArgumentParser(
        description='''\n
Load configuration:\n
1. Check if your system points to a valid configuration file
2. Parse your configuration file and display the root and build directory,
 as well as the modules that have been built
          '''
    )

    parser = add_config_arguments(parser)

    options = parser.parse_args()

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    config = get_config(options)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ banners ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    git_banner(config.get_root(), version=config.get_version())

    config.compute_modules_info()

    config.light_dump()

    print('\n\n' + '~' * 72 + '\n')
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')
    return 0


if __name__ == "__main__":
    sys.exit(main())
