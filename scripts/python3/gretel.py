#!/usr/bin/env python3
r"""@author TELEMAC-MASCARET Consortium
    @brief Run the recollection step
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
from execution.run import runGRETEL
from execution.get import getGretelCmd


def main():
    """ Main function of gretel """
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading Options and Configurations\n'+72*'~'+'\n')
    parser = argparse.ArgumentParser(\
            description='Run the merging step (gretel)')
    parser.add_argument(\
              "-c", "--configname",
              dest='configName',
              default="",
              help="specify configuration name, default is randomly found in "\
                     "the configuration file")
    parser.add_argument(\
              "-f", "--configfile",
              dest='configFile',
              default="",
              help="specify configuration file, default is systel.cfg")
    parser.add_argument(\
              "-r", "--rootdir",
              dest='rootDir',
              default="",
              help="specify the root, default is taken from config file")
    parser.add_argument(\
              "--input-file",
              dest="inputFile",
              default='',
              help="Name of gretel parameter file (GRETEL.PAR). "\
                     "This option will surcharge all the others")
    parser.add_argument(\
              "--geo-file",
              dest="geo_file",
              default='T2DGEO',
              help="Name of the geometry file associated with the "\
                     "file to be merged")
    parser.add_argument(\
              "--geo-file-format",
              dest="geo_file_fmt",
              default='SERAFIN',
              help="Format of the geometry file(SERAFIN,SERAFIND or MED), "\
                     "default is SERAFIN")
    parser.add_argument(\
              "--res-file",
              dest="res_file",
              default='T2DRES',
              help="Name of the file to be merged")
    parser.add_argument(\
              "--res-file-format",
              dest="res_file_fmt",
              default='SERAFIN',
              help="Format of the geometry file(SERAFIN,SERAFIND or MED), "\
                     "default is SERAFIN")
    parser.add_argument(\
              "--bnd-file",
              dest="bndFile",
              default='T2DCLI',
              help="Name of the boundary file")
    parser.add_argument(\
              "--ncsize",
              dest="ncsize",
              default=8,
              help="Number of partitions (should be equal to number of "\
                     "parallel processors), default is 8")
    parser.add_argument(\
              "--nplan",
              dest="nplan",
              default=0,
              help="Number of horizontal levels ,default is 0")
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
        print('\nNot able to get to the configuration file: ' + \
                args.configFile + '\n')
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
            bnd = f.readline().strip('\n')
            res_file = f.readline().strip('\n')
            res_file_fmt = f.readline().strip('\n')
            ncsize = f.readline().strip('\n')
            nplan = f.readline().strip('\n')
    else:
        geo_file = args.geo_file
        geo_file_fmt = args.geo_file_fmt
        bnd = args.bndFile
        res_file = args.res_file
        res_file_fmt = args.res_file_fmt
        ncsize = args.ncsize
        nplan = args.nplan

    # Getting partel command from configuration
    pbin = path.join(args.rootDir, 'builds', args.configName, 'bin')
    grecmd = getGretelCmd(pbin, cfg)
    # Running paritionning

    runGRETEL(grecmd, res_file, res_file_fmt, geo_file, geo_file_fmt, bnd,
              ncsize, nplan, False)

    print('\n\nMy work is done\n\n')
    sys.exit(0)

if __name__ == "__main__":
    main()
