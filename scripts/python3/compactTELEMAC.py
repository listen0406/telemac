#!/usr/bin/env python3
r"""@author TELEMAC-MASCARET Consortium

    @brief Genration of compacted file from sources, configuration, examples

"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
from os import path, sep
import sys
from shutil import copytree, ignore_patterns
from argparse import ArgumentParser, RawDescriptionHelpFormatter
# ~~> dependencies towards other pytel/modules
from utils.files import createDirectories, removeDirectories, tel_zip, copyFile
from utils.messages import svn_banner
from config import add_config_argument, update_config, CFGS

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban; Noemie Durand"
__date__ = "$19-Jul-2010 08:51:29$"


def main():
    """ Main function of compactTELEMAC """
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nLoading Options and Configurations\n'+72*'~'+'\n')
    parser = ArgumentParser(
        formatter_class=RawDescriptionHelpFormatter,
        description=('''\n\
Compact the TELEMAC system files, into various archived:\n
1. archiving sources if necessary
2. archiving examples if necessary
3. archiving binaries if necessary
4. ...
        '''),
        usage=' (--help for help)\n---------\n       =>'
              '  %(prog)s [options] \n---------')
    parser = add_config_argument(parser)
    parser.add_argument(
        "-a", "--archiveName", metavar="archive name",
        dest="archiveName", default='',
        help="specify the archive name, default is taken as the config name")
    parser.add_argument(
        "-m", "--modules", metavar="modules",
        dest="modules", default='',
        help="specify the list modules, default is taken from config file")
    parser.add_argument(
        "--src", action="store_true",
        dest="srcOnly", default=False,
        help="create a zip containing only the sources i.e. the "
             "bare minimum to use telemac-mascaret")
    parser.add_argument(
        "--examples", action="store_true",
        dest="examplesOnly", default=False,
        help="create a zip containing only the sources i.e. the "
             "bare minimum to use telemac-mascaret")
    options = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    update_config(options)
    root_dir = CFGS.get_root()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ banners ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    svn_banner(root_dir)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for only one common root and zipper ~~~~~~~~~~~~~~~~~~~
    CFGS.compute_zip_info(CFGS.cfgname)
    cfg = CFGS.configs[CFGS.cfgname]
    version = cfg['version']
    zip_ext = cfg['ZIPPER']

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ srcOnlly is independent of config ~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if options.srcOnly:
        # ~~> create the archive directory
        if options.archive_name != '':
            archive_name = options.archiveName
        else:
            archive_name = 'otm_'+version+'-src'
        print('\n\nArchive ' + archive_name + '\n'+'~'*72+'\n')
        pc = path.join(root_dir, archive_name)
        if path.exists(pc):
            removeDirectories(pc)
        createDirectories(pc)
        # ~~> copy the content of the following dirs into the archive directory
        dirs = ['optionals', 'scripts', 'sources', 'documentation', 'configs']
        for pid in dirs:
            pi = path.join(root_dir, pid)
            po = pi.replace(root_dir, pc)
            copytree(pi, po, ignore=ignore_patterns('.svn', '*.pyc'))
            print('    +> '+pi)
        # ~~> copy the following files into the archive directory
        files = ['NEWS.txt', 'README.txt']
        for pid in files:
            pi = path.join(root_dir, pid)
            po = pi.replace(root_dir, pc)
            copyFile(pi, po)
            print('    +> '+pi)
        # ~~> prepare an empty diretory for future builds
        pid = path.join(root_dir, 'builds')
        po = pid.replace(root_dir, pc)
        createDirectories(po)
        # ~~> zipping the archive directory
        print('\n... now packaging ' + archive_name)
        tel_zip(archive_name, pc, zip_ext)
        # ~~> cleaning the archive directory
        print('\n... now cleaning ')
        removeDirectories(pc)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ examplesOnly is independent of config ~~~~~~~~~~~~~~~~~~~~~~~
    elif options.examplesOnly:
        # ~~> create the archive directory
        if options.archiveName != '':
            archive_name = options.archive_name
        else:
            archive_name = 'otm_'+version+'-examples'
        print('\n\nArchive ' + archive_name + '\n'+'~'*72+'\n')
        pc = path.join(root_dir, archive_name)
        if path.exists(pc):
            removeDirectories(pc)
        createDirectories(pc)
        # ~~> copy the content of the following dir into the archive directory
        dirs = ['examples']
        for pid in dirs:
            pi = path.join(root_dir, pid)
            po = pi.replace(root_dir, pc)
            copytree(pi, po, ignore=ignore_patterns('.svn', '*.pyc'))
            print('    +> '+pi)
        # ~~> zipping the archive directory
        print('\n... now packaging ' + archive_name)
        tel_zip(archive_name, pc, zip_ext)
        # ~~> cleaning the archive directory
        print('\n... now cleaning ')
        removeDirectories(pc)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    else:
        for cfgname in CFGS.configs:
            if options.modules != '':
                cfg['modules'] = \
                    options.modules.replace(',', ' ')\
                                   .replace(';', ' ').replace('.', ' ')
            # parsing for proper naming
            CFGS.compute_compact_info(cfgname)
            print('\n\nScanning the following:\n'+'~'*72+'\n')
            print('    +> configuration: ' + cfgname)
            if 'brief' in cfg:
                print('\n    +> '+'\n    |  '.join(cfg['brief']
                                                   .split('\n')) + '\n')
            print('    +> root:          ' + cfg['root'])
            print('    +> modules:       ' + cfg['modules']
                  + '\n\n'+'~'*72+'\n')

    # ~~ Scans all source files to build a relation database ~~~~~~~~~~~
            if cfg['MODULES'] == {}:
                raise Exception('\nNot able to find any modules within'
                      'your root directory {}\n'.format(cfg['root']))

            # ~~> create the archive directory
            if options.archiveName != '':
                archive_name = options.archiveName
            else:
                archive_name = 'otm_'+version+'-builds-'+cfgname
            print('\n\nArchive ' + archive_name + '\n'+'~'*72+'\n')
            pc = path.join(root_dir, archive_name)
            if path.exists(pc):
                removeDirectories(pc)
            createDirectories(pc)
            # ~~> copy the content of the following dir
            # into the archive directory
            dirs = ['builds'+sep+cfgname, 'scripts', 'sources', 'configs']
            for pid in dirs:
                pi = path.join(root_dir, pid)
                po = pi.replace(root_dir, pc)
                copytree(pi, po, ignore=ignore_patterns('.svn', '*.pyc'))
                print('    +> '+pi)
            # ~~> zipping the archive directory
            print('\n... now packaging ' + cfgname)
            tel_zip(cfgname, pc, cfg['ZIPPER'])
            # ~~> cleaning the archive directory
            print('\n... now cleaning ')
            removeDirectories(pc)

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')

    sys.exit(0)


if __name__ == "__main__":
    main()
