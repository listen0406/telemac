#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

@brief Run the partiotionning step
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
import sys
from os import path, environ
from collections import OrderedDict
import argparse
import pandas as pd
# ~~> dependencies towards other pytel/modules
from config import add_config_argument, update_config, CFGS
from execution.telemac_cas import TelemacCas
from utils.exceptions import TelemacException


def translate(cas):
    """
    Translating cas_file in french and english

    @param cas (TelemacCas) steering file
    """
    print("\n ~> Translating {}".format(path.basename(cas.file_name)))
    cas.write_fr_gb()


def sort(cas, keep_comments):
    """
    Sorting steering file using rubriques order

    @param cas (TelemacCas) steering file

    @parma keep_comments (bool) If true sort will append comments from original
    file at the end of the file
    """

    root, ext = path.splitext(cas.file_name)

    out_file = root + "_sorted" + ext

    print("\n ~> Sorting {}".format(path.basename(cas.file_name)))
    cas.write(out_file, keep_comments=keep_comments)


def check_cas(cas):
    """
    Does some check on the steering file

    @param cas (TelemacCas) steering file
    """
    if cas.lang == 'fr':
        default = 'DEFAUT'
    else:
        default = 'DEFAUT1'

    print("\n~> Checking steering file")

    print("\nChecking default values:\n")
    for key in cas.values:
        data = cas.dico.data[key]
        if default in data:
            if cas.values[key] == data[default]:
                print('{} set to default value {}'.format(key, data[default]))


def diff_cas(cas_names, csv_name, module, delimiter=',', allkey=False):
    """ Write a .csv file of keyword Damocles differences between .cas files

    @param cas_names (list/tuple) list of .cas Telemac steering files
    @param csv_name (string) name of the .csv to write to show the differences
    @param module (str) name of the common Telemac module for all the .cas
    @param all (bool) If True all keyword added in csv otherwise only the ones
    where there is a difference
    @param delimiter (str) separator for the csv file
    """
    # Test the module name
    telmod = ('khione', 'telemac3d', 'postel3d', 'telemac2d', 'stbtel',
              'sisyphe', 'gaia', 'waqtel', 'tomawac', 'artemis')
    if not module in telmod:
        raise TelemacException('The module name is unknown')
    # Test the presence of .cas files
    if (not isinstance(cas_names, list)) & (not isinstance(cas_names, tuple)):
        raise TelemacException("The parameter 'cas_names' is not a list/tuple")

    if len(cas_names) < 2:
        raise TelemacException('At least two .cas files are expected')

    for i, cas_name in enumerate(cas_names):
        if not isinstance(cas_name, str):
            raise TelemacException('cas_names[%d] is not string' % i)

    # Test csv_name
    if not isinstance(csv_name, str):
        raise TelemacException('csv_name is not string')

    # Save info on the current directory
    # curdir = getcwd()

    # The Damocles dictionary name of the module
    dico_name = path.join(environ['HOMETEL'], "sources", module,
                          module+'.dico')

    # Read all the .cas files
    cases = list()
    for file_name in cas_names:
        cases.append(TelemacCas(file_name, dico_name, check_files=False).values)

    # Merge all the steering files keywords
    merged_keyword = OrderedDict()
    listall = set(cases[0])
    for k in cases[1:]:
        listall = listall | set(k)
    listall = sorted(listall)
    for k in listall:
        merged_keyword[k] = list()
    for cas in cases:
        for k in listall:
            merged_keyword[k].append(cas.get(k, None))

    # Identify the rows of equal values
    merged_list = list(merged_keyword.items())
    line = list()

    # Identify lines where values are all the same
    if not allkey:
        for k, valist in enumerate(merged_list):
            if all(x == valist[1][0] for x in valist[1]):
                line.append(k)

    # Write the .csv file using a DataFrame
    diffarray = pd.DataFrame.from_dict(merged_keyword, orient='index',
                                       columns=cas_names)

    if not allkey:
        # Remove rows with no difference
        diffarray = diffarray.drop(diffarray.index[line])

    # diffarray.drop_duplicates(inplace=True, keep=False)
    diffarray.to_csv(csv_name)


def main():
    """ Main function of manip_cas.py """
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading Options and Configurations\n'+72*'~'+'\n')
    parser = argparse.ArgumentParser(
        description='Manipulation on steering files')
    parser = add_config_argument(parser)
    parser.add_argument(
        "module",
        choices=['postel3d', 'telemac2d', 'telemac3d', 'tomawac', 'artemis',
                 'sisyphe', 'waqtel', 'khione', 'stbtel'],
        help="Name of the module for which to translate")
    parser.add_argument(
        "-t", "--translate", action="store_true",
        dest="translate", default=False,
        help="Generate a french and english version of the steering file "
             "(cas_file suffixed with _fr and _gb)")

    parser.add_argument(
        "-s", "--sort", action="store_true",
        dest="sort", default=False,
        help="Rewrites the steering file using rubriques to sort the keywords "
             "cas_file suffixed with _sorted")

    parser.add_argument(
        "--diff", action="store_true",
        dest="diff", default=False,
        help="Diff between all steering files give as argument into a csv file."
             " By default only the different keyword will be in the file add "
             "option --all to have them all")

    parser.add_argument(
        "--keep-comments", action="store_true",
        dest="keep_comments", default=False,
        help="When sorting will append all original comments "
             "at the end of the file")

    parser.add_argument(
        "cas_files",
        help="Name of the steering file to read", nargs='+')

    # Options for csv file
    parser.add_argument(
        dest="csv_name",
        help="Name of the output csv file")

    parser.add_argument(
        "--delimiter",
        dest="delimiter", default=";",
        help="Delimiter in the csv file")

    parser.add_argument(
        "--all", action="store_true",
        dest="allkey", default=False,
        help="If given will When sorting will append all original comments "
             "at the end of the file")

    parser.add_argument(
        "--show", action="store_true",
        dest="show", default=False,
        help="If given will When sorting will append all original comments "
             "at the end of the file")

    args = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    update_config(args)
    cfg = CFGS.configs[CFGS.cfgname]
    CFGS.compute_execution_info()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # Searching for the dictionary associated with the steering case
    dico_file = path.join(cfg['MODULES'][args.module]['path'],
                          args.module+'.dico')
    if not path.exists(dico_file):
        raise TelemacException(
            'Could not find the dictionary file: {}'.format(dico_file))

    cas = TelemacCas(args.cas_files[0], dico_file, check_files=False)
    check_cas(cas)

    if args.translate:
        translate(cas)
    if args.sort:
        sort(cas, args.keep_comments)
    elif args.translate:
        translate(cas)
    elif args.sort:
        sort(cas, args.keep_comments)
    elif args.diff:
        diff_cas(args.cas_files, args.csv_name, args.module,
                 delimiter=args.delimiter, allkey=args.allkey)
    else:
        print(cas)

    print('\n\nMy work is done\n\n')
    sys.exit(0)


if __name__ == "__main__":
    main()
