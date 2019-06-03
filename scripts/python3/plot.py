#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief Simple plots
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from postel.plot_actions import var_parser, var_plot,\
                                mesh2d_parser, mesh2d_plot
from argparse import ArgumentParser

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

def main():
    """
    Main function of the converter
    """

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nInterpreting command line options\n'+'~'*72+'\n')

    parser = ArgumentParser()
    subparser = parser.add_subparsers(help='plot command to do', dest='command')

    subparser = mesh2d_parser(subparser)
    subparser = var_parser(subparser)

    options = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads code name ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    command = options.command

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    if command == 'mesh2d':
        mesh2d_plot(options.input_file, options.bnd_file, options.bnd,
                    options.liq_bnd, options.fig_name)
    elif command == 'var':
        var_plot(options.input_file, options.var, options.record,
                 options.time, options.mesh, options.fig_name)
    else:
        parser.print_help()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')

    sys.exit(0)

if __name__ == "__main__":
    main()
