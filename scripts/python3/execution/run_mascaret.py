#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium
"""
import shutil
import sys
from argparse import ArgumentParser, RawDescriptionHelpFormatter
from os import path, remove

from configuration.cfg import add_config_arguments, get_config
from utils.exceptions import TelemacException
from utils.messages import Messages, git_banner


def create_mascaret_files(cas):
    """
    Creates if not there the following files in the current folder:
    FichierCas.txt That contains the name of the steering file
    Abaques.txt ???
    Controle.txt ???

    param cas (str) Name of the cas file given as argument
    """
    # Always creating FichierCas.txt
    if path.isfile("FichierCas.txt"):
        remove("FichierCas.txt")

    print("~+> Creating FichierCas.txt")
    with open("FichierCas.txt", "w") as fobj:
        fobj.write("'" + cas + "'\n")

    # Copy the Abaques, Controle and dico_Courlis files if necessary
    data_dir = get_config().get_module_info("mascaret")["data"]
    files = ["Abaques.txt", "Controle.txt", "dico_Courlis.txt"]
    for data_file in files:
        if not path.isfile(data_file):
            print(f"~+> Copying {data_file}")
            shutil.copyfile(path.join(data_dir, data_file), data_file)


def main():
    """
    Main function that runs the mascaret executable in the current folder
    """

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading configuration \n'+72*'~'+'\n')
    parser = ArgumentParser(
        formatter_class=RawDescriptionHelpFormatter,
        description=('''\n\
Run the mascaret executable in the current folder, given a CAS file.
        '''))
    parser.add_argument("args", nargs='*')
    # ~~> Environment
    parser = add_config_arguments(parser)
    parser.add_argument(
        "-s", "--sortiefile", action="store_true", dest="sortie_file",
        default=False,
        help="specify whether there is a sortie file, default is no")
    parser.add_argument(
        "-b", "--bypass", action="store_true",
        dest="bypass", default=False,
        help="will bypass execution failures and try to carry on "
             "(final report at the end)")
    options = parser.parse_args()

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    config = get_config(options.root_dir)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ banners ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    git_banner(config.get_root(), version=config.get_version())

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Works for one configuration only ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if len(options.args) < 1:
        print('\nThe name of the CAS file is required\n')
        parser.print_help()
        return 1

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reads command line arguments ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    cas = options.args[0]
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Works for only one configuration ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    xcpts = Messages()

    # still in lower case
    # parsing for proper naming
    config.compute_execution_info()

    create_mascaret_files(cas)

    mascaret_exe = get_config().get_module_info('mascaret')['exe']
    if not path.exists(mascaret_exe):
        raise TelemacException(
            f'\nNot able to find MASCARET executable: '
            f'{mascaret_exe}\n\n ... you may need to build it'
        )

    _, code = xcpts.run_cmd(mascaret_exe, options.bypass)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reporting errors ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if xcpts.not_empty() or code != 0:
        print('\n\nHummm ... I could not complete my work.\n'+'~'*72
              + xcpts.except_messages())
        return 1

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    else:
        print('\n\nMy work is done\n\n')
        return 0


if __name__ == "__main__":
    sys.exit(main())
