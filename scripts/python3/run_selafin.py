#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   Manipulation of selafin files
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from argparse import ArgumentParser
# ~~> dependencies towards other modules
from pretel.manip_selafin import scan, spec, chop, alter, merge, diff, \
                                 sample, subdivide, tesselate, calcs
from utils.exceptions import TelemacException

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#
def print_actions_help():
    """ Print help for the list of actions """
    print(\
'''\n
Tools for handling SELAFIN files and TELEMAC binary related in python\n
P   ossible actions:\n
    scan        will print information about the SELAFIN, such as variables,
                their vales etc.
    spec        will print information about a spectral file (also SELAFIN),
                such as frequencies, periodes, etc.
    chop        will chop a SELAFIN given a new set of time range and step (but
                 alter is better)
    alter       will alter a SELAFIN file, choping or modifying time,
                converting its coordinates, extracting variables, etc.
    merge       will merge two files together, whether they are continuous
                simulations (same variables) or putting variables together
                (same time definition)
    subdivide   will subdivide a mesh by one iteration (splitting all triangles
                in four others)
            ''')


def add_arg(parser, name):
    """
    Add the argument name to parser

    @param (argparse.ArgumentParser) The parser
    @param name of the argument to add
    """
    if name == 'xvars':
        parser.add_argument(\
            "-v", "--vars",
            dest="xvars", default=None,
            help="specify which variables should remain (','-delimited)")
    elif name == 'core':
        parser.add_argument(\
            "-c", "--core", action="store_true",
            dest="core", default=False,
            help="specify whether to print statistics on the core "
                 "variables")
    elif name == 'time':
        parser.add_argument(\
            "-f", "--from",
            dest="tfrom", default="1",
            help="specify the first frame included")
        parser.add_argument(\
            "-s", "--stop",
            dest="tstop", default="-1",
            help="specify the last frame included "
                 "(negative from the end)")
        parser.add_argument(\
            "-d", "--step",
            dest="tstep", default="1",
            help="specify the step for the extraction of frames")
    elif name == 'replace':
        parser.add_argument(\
            "-r", "--replace", action="store_true",
            dest="freplace", default=False,
            help="if present, the output file will eventualy replace "\
                 "the input file")
    elif name == 'atitle':
        parser.add_argument(\
            "--title",
            dest="atitle", default=None,
            help="set the title of the SLF")
    elif name == 'areset':
        parser.add_argument(\
            "--reset", action="store_true",
            dest="areset", default=False,
            help="reset AT to zero second")
    elif name == 'adate':
        parser.add_argument(\
            "--date",
            dest="adate", default=None,
            help="set the start date of the SLF (dd-mm-yyyy)")
    elif name == 'atime':
        parser.add_argument(\
            "--time",
            dest="atime", default=None,
            help="set the start time of the SLF (hh:mm:ss)")
    elif name == 'eswitch':
        parser.add_argument(\
            "--endian", action="store_true",
            dest="eswitch", default=False,
            help="switch between endian encoddings")
    elif name == 'fswitch':
        parser.add_argument(\
            "--float", action="store_true",
            dest="fswitch", default=False,
            help="switch between DOUBLE and SINGLE precision float")
    elif name == 'aswitch':
        parser.add_argument(\
            "--switch", action="store_true",
            dest="aswitch", default=False,
            help="switch between VARIABLES and CLANDESTINES")
    elif name == 'aname':
        parser.add_argument(\
            "--name",
            dest="aname", default=None,
            help="change the name of a VARIABLE: 'OLD VAR=NEW VAR'")
    elif name == 'modif_time':
        parser.add_argument(\
            "--T+?",
            dest="atp", default="0",
            help="adds to the ATs")
        parser.add_argument(\
            "--T*?",
            dest="atm", default="1",
            help="scales the ATs")
    elif name == 'convert':
        parser.add_argument(\
            "--sph2ll",
            dest="sph2ll", default=None,
            help="convert from spherical to longitude-latitude")
        parser.add_argument(\
            "--ll2sph",
            dest="ll2sph", default=None,
            help="convert from longitude-latitude to spherical")
        parser.add_argument(\
            "--ll2utm",
            dest="ll2utm", default=None,
            help="convert from longitude-latitude to UTM")
        parser.add_argument(\
            "--utm2ll",
            dest="utm2ll", default=None,
            help="convert from UTM to longitude-latitude")
    elif name == 'modif_coord':
        parser.add_argument(\
            "--X+?",
            dest="axp", default="0",
            help="adds to the meshx")
        parser.add_argument(\
            "--X*?",
            dest="axm", default="1",
            help="scales the meshx")
        parser.add_argument(\
            "--Y+?",
            dest="ayp", default="0",
            help="adds to the meshy")
        parser.add_argument(\
            "--Y*?",
            dest="aym", default="1",
            help="scales the meshy")
    elif name == 'modif_var':
        parser.add_argument(\
            "--Z?",
            dest="azname", default=None,
            help="will filter Z+ znd Z* ((Z* * val )+ Z+) operations on that VARIABLE name")
        parser.add_argument(\
            "--Z+?",
            dest="azp", default="0",
            help="adds to the VARIABLE")
        parser.add_argument(\
            "--Z*?",
            dest="azm", default="1",
            help="scales the VARIABLE")
    elif name == 'accuracy':
        parser.add_argument(\
            "--accuracy",
            dest="accuracy", default="5",
            help="significant figures for text display")
    elif name == 'points':
        parser.add_argument(\
            "--points",
            dest="points", default=None,
            help="extract data only at those locations")
        parser.add_argument(\
            "--nodes",
            dest="nodes", default=None,
            help="extract data only at those nodes")
    elif name == 'parallel':
        parser.add_argument(\
            "--parallel", action="store_true",
            dest="parallel", default=False,
            help="if option there, will assume input files have not been "\
                  "recollected, in which case you also need one example "\
                  "of the global file")
    else:
        print("Unknow options to add to parser: {}".format(name))
        print("Blame is on the developer")
        sys.exit(1)

    return parser

def scan_parser(parser):
    """ Generate parser fo scan action """

    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'core')
    parser = add_arg(parser, 'time')

    return parser

def spec_parser(parser):
    """ Generate parser fo spec action """
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'core')
    parser = add_arg(parser, 'time')
    parser = add_arg(parser, 'accuracy')

    return parser

def chop_parser(parser):
    """ Generate parser fo chop action """
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'time')
    parser = add_arg(parser, 'eswitch')
    parser = add_arg(parser, 'fswitch')
    parser = add_arg(parser, 'replace')
    parser = add_arg(parser, 'parallel')

    return parser

def alter_parser(parser):
    """ Generate parser fo alter action """
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'time')
    parser = add_arg(parser, 'replace')
    parser = add_arg(parser, 'parallel')
    parser = add_arg(parser, 'atitle')
    parser = add_arg(parser, 'areset')
    parser = add_arg(parser, 'adate')
    parser = add_arg(parser, 'atime')
    parser = add_arg(parser, 'aswitch')
    parser = add_arg(parser, 'eswitch')
    parser = add_arg(parser, 'fswitch')
    parser = add_arg(parser, 'aname')
    parser = add_arg(parser, 'modif_time')
    parser = add_arg(parser, 'modif_coord')
    parser = add_arg(parser, 'modif_var')
    parser = add_arg(parser, 'convert')

    return parser

def merge_parser(parser):
    """ Genrate parser for merge """
    parser = add_arg(parser, 'parallel')
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'atitle')
    parser = add_arg(parser, 'areset')
    parser = add_arg(parser, 'adate')
    parser = add_arg(parser, 'atime')
    parser = add_arg(parser, 'aswitch')
    parser = add_arg(parser, 'eswitch')
    parser = add_arg(parser, 'fswitch')
    parser = add_arg(parser, 'aname')
    parser = add_arg(parser, 'modif_time')
    parser = add_arg(parser, 'modif_coord')
    parser = add_arg(parser, 'modif_var')

    return parser


def diff_parser(parser):
    """ Generate parser for diff """
    return parser

def sample_parser(parser):
    """ Generate parser for sample """
    parser = add_arg(parser, 'parallel')
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'time')

    return parser

def subdivide_parser(parser):
    """ Generate parser for subdivide """
    parser = add_arg(parser, 'replace')

    return parser

def tesselate_parser(parser):
    """ Generate parser for tesselate """
    parser = add_arg(parser, 'replace')
    parser = add_arg(parser, 'convert')

    return parser

def calcs_parser(parser):
    """ Generate parser for parser """
    parser = add_arg(parser, 'parallel')
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'time')
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'xvars')
    parser = add_arg(parser, 'modif_time')
    parser = add_arg(parser, 'modif_coord')
    parser = add_arg(parser, 'modif_var')
    parser = add_arg(parser, 'eswitch')
    parser = add_arg(parser, 'fswitch')

    return parser


def main():
    """
    Options for each code name
        scan [--core] *.slf [*.slf]
        + '--core': print statistics on all variables, for each time step with
                      the core of all SELAFIN file present in args
        chop [--from] [--step] [--stop] in.slf out.slf
        + '--from': first frame included in out.slf
        + '--step': step used to extract the appropriate frame for out.slf
        + '--stop': last frame included in out.slf (unless step jumps over it)
          frame numbers (from and stop) being numbered from 0
        + '--vars': list those variables that are being extracted (all if empty)
        + '--replace': replace the input file by the output file, in which case
          multiple input files can be used
        alter [--title] [--date] [--time] ...
    """

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nInterpreting command line options\n'+'~'*72+'\n')
    action = sys.argv[1]

    parser = ArgumentParser()
    parser.add_argument("code", default=None, \
            choices=['scan', 'spec', 'chop', 'alter', 'merge', 'diff', 'calcs',
                     'crunch', 'transf', 'sample', 'subdivide', 'tessalate'])
    parser.add_argument("args", metavar='SELAFIN file(s)', nargs="+")

    if action == "chop":
        parser = chop_parser(parser)
    elif action == "scan":
        parser = scan_parser(parser)
    elif action == "spec":
        parser = spec_parser(parser)
    elif action == "alter":
        parser = alter_parser(parser)
    elif action == "merge":
        parser = merge_parser(parser)
    elif action == "diff":
        parser = diff_parser(parser)
    elif action in ["calcs", 'crunch', 'transf']:
        parser = calcs_parser(parser)
    elif action == "sample":
        parser = sample_parser(parser)
    elif action == "subdivide":
        parser = subdivide_parser(parser)
    elif action == "tessalate":
        parser = tesselate_parser(parser)
    else:
        print_actions_help()
        sys.exit(1)

    options = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads code name ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    code_name = options.code

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of SCAN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if code_name == 'scan':
        scan(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of SPECTRAL file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'spec':
        spec(options)


# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of CHOP ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'chop':
        chop(options)


# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of ALTER ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'alter':
        alter(options)


# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of MERGE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'merge':
        merge(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of DIFF ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'diff':
        diff(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of SAMPLE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'sample':
        sample(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of CALCS and CRUNCH ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'calcs' or code_name == 'crunch' or code_name == 'transf':
        calcs(options, code_name)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of SUBDIVIDE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'subdivide':
        subdivide(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of TESSELLATE ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    elif code_name == 'tessellate':
        tesselate(options)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Case of UNKNOWN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    else:
        raise TelemacException(\
                '\nDo not know what to do with '
                'this code name: {}'.format(code_name))

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')

    sys.exit(0)

if __name__ == "__main__":
    main()
