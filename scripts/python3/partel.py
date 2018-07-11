#!/usr/bin/env python3
r"""@author TELEMAC-MASCARET Consortium

@brief Run the partiotionning step
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
import sys
from os import path, walk, environ
import argparse
# ~~> dependencies towards the root of pytel
from config.parseConfigFile import parseConfigFile
from config.parseConfig_RunningTELEMAC import parseConfig_RunningTELEMAC
# ~~> dependencies towards other pytel/modules
from execution.run import runPARTEL
from execution.get import getPartelCmd


def main():
    """ Main function of partel.py """
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading Options and Configurations\n'+72*'~'+'\n')
    parser = argparse.ArgumentParser(
        description='Run the partitionning step (partel)')
    parser.add_argument(
        "-c", "--configname",
        dest='configName',
        default="",
        help="specify configuration name, default is randomly "
             "found in the configuration file")
    parser.add_argument(
        "-f", "--configfile",
        dest='configFile',
        default="",
        help="specify configuration file, default is systel.cfg")
    parser.add_argument(
        "-r", "--rootdir",
        dest='rootDir',
        default="",
        help="specify the root, default is taken from config file")
    parser.add_argument(
        "--input-file",
        dest="inputFile",
        default='',
        help="Name of partel parameter file (PARTEL.PAR)."
             " This option will surcharge all the others")
    parser.add_argument(
        "--file",
        dest="geoFile",
        default='T2DGEO',
        help="Name of the file to be partitionned")
    parser.add_argument(
        "--file-format",
        dest="geoFileFmt",
        default='SERAFIN',
        help="Format of the geometry file(SERAFIN,SERAFIND or MED), "
             "default is SERAFIN")
    parser.add_argument(
        "--bnd-file",
        dest="bndFile",
        default='T2DCLI',
        help="Name of the boundary file associated to the mesh file, "
             "default is T2DCLI")
    parser.add_argument(
        "--ncsize",
        dest="ncsize",
        default=8,
        help="Number of partitions (should be equal to number of "
             "parallel processors), default is 8")
    parser.add_argument(
        "--section-name",
        dest="sectionFile",
        default='',
        help="Name of the section file, default no section file")
    parser.add_argument(
        "--zone-name",
        dest="zoneFile",
        default='',
        help="Name of the zone file, default no zone file")
    parser.add_argument(
        "--weir-name",
        dest="weirFile",
        default='',
        help="Name of the weir file, default no weir file")
    parser.add_argument(
        "--partitioning-method",
        dest="partitionningMethod",
        default=1,
        help="Method used for the partitionning (1:metis, 2:scotch)")
    args = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # path to the root
    hometel = ''
    if 'HOMETEL' in environ:
        hometel = environ['HOMETEL']
    if args.rootDir == '':
        args.rootDir = hometel
    # user configuration name
    usetelcfg = ''
    if 'USETELCFG' in environ:
        usetelcfg = environ['USETELCFG']
    if args.configName == '':
        args.configName = usetelcfg
    # user configuration file
    systelcfg = path.join(hometel, 'configs')
    if 'SYSTELCFG' in environ:
        systelcfg = environ['SYSTELCFG']
    if args.configFile != '':
        systelcfg = args.configFile
    if path.isdir(systelcfg):
        systelcfg = path.join(systelcfg, 'systel.cfg')
    args.configFile = systelcfg

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    if not path.isfile(args.configFile):
        print('\nNot able to get to the configuration file: '
              + args.configFile + '\n')
        dircfg = path.abspath(path.dirname(args.configFile))
        if path.isdir(dircfg):
            print(' ... in directory: ' + dircfg + '\n ... use instead: ')
            _, _, filenames = next(walk(dircfg))
            for fle in filenames:
                _, tail = path.splitext(fle)
                if tail == '.cfg':
                    print('    +> '+fle)
        raise Exception('Error in configuration file')

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reporting errors ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    cfgs = parseConfigFile(args.configFile, args.configName)
    if 'root' not in cfgs[args.configName]:
        cfgs[args.configName]['root'] = hometel
    if args.rootDir != '':
        cfgs[args.configName]['root'] = path.abspath(args.rootDir)
    cfg = parseConfig_RunningTELEMAC(cfgs[args.configName])
    if args.inputFile != "":
        with open(args.inputFile, 'r') as f:
            geo_file = f.readline().strip('\n')
            geo_file_fmt = f.readline().strip('\n')
            bnd_file = f.readline().strip('\n')
            ncsize = f.readline().strip('\n')
            part_method = f.readline().strip('\n')
            section_file = f.readline().strip('\n')
            zone_file = f.readline().strip('\n')
            weir_file = f.readline().strip('\n')
    else:
        geo_file = args.geoFile
        geo_file_fmt = args.geoFileFmt
        bnd_file = args.bndFile
        ncsize = args.ncsize
        section_file = args.sectionFile
        zone_file = args.zoneFile
        weir_file = args.weirFile
        part_method = args.partitionningMethod

    # Getting partel command from configuration
    pbin = path.join(args.rootDir, 'builds', args.configName, 'bin')
    parcmd = getPartelCmd(pbin, cfg, {'mpi': ''})
    # Running paritionning

    runPARTEL(parcmd, geo_file, geo_file_fmt, bnd_file, ncsize, False,
              section_file, zone_file, weir_file,
              geo_file, geo_file_fmt, part_method)

    print('\n\nMy work is done\n\n')
    sys.exit(0)


if __name__ == "__main__":
    main()
