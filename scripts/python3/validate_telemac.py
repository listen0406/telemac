#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium
   @brief
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
import time
from os import path, walk
from argparse import ArgumentParser, RawDescriptionHelpFormatter
# ~~> dependencies towards other pytel/modules
from utils.messages import Messages, svn_banner
from utils.files import check_sym_link
from utils.exceptions import TelemacException
from vvytel.report_class import Report
from vvytel.parser_xml import run_xml
from vvytel.run_notebook import run_notebook
from config import update_config, CFGS
from runcode import add_runcode_argument

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

TAGS = ["telemac2d",
        "telemac3d",
        "mascaret",
        "sisyphe",
        "nestor",
        "tomawac",
        "aed",
        "waqtel",
        "python2",
        "python3",
        "postel3d",
        "stbtel",
        "khione",
        "artemis",
        "gaia",
        "full_valid",
        "med"]

def run_validation(xml_file, xml, report_name, root, version, reports, xcpts,
                   bypass, run_only):
    """
    Running a single xml

    @param xml_file (string) The xml to run
    @param report_name (string) Name of the report
    @param root (string) Path to the root of TELEMAC-MASCARET
    @param version (string) version of software.
    @param reports (Report) class containing reports
    @param xcpts (Message) Error handler
    @param bypass (boolean) If True exception are bypassed
    @param run_only (boolean) If True only action are done
    """
    report = reports.add(report_name, root, version)
    l_rep = []
    if xml_file.replace(root, '') in report:
        l_rep = report[xml_file.replace(root, '')]['casts']
    try:
        tic = time.time()
        l_rep = run_xml(path.realpath(xml_file), xml, l_rep,
                        bypass, run_only)
        toc = time.time()
        report.update({xml_file.replace(root, ''):\
                      {'duration': toc - tic,
                       'file': path.realpath(xml_file),
                       'casts': l_rep}})
    except Exception as exc:
        if bypass:
            # TODO: Update report differently
            xcpts.add_messages([{'name':xml_file,
                                 'msg':str(exc)}])
            report.update({xml_file.replace(root, ''): \
                {'duration': 0,
                 'file': path.realpath(xml_file).replace(root, ''),
                 'casts': [{'xref': '*****',
                            'fail': True,
                            'warn': True,
                            'updt': True,
                            'rank': -1,
                            'value': 0,
                            'title': repr(exc)}]
                }})
        else:
            raise exc

def run_validation_notebooks(root, bypass, timeout, update, xcpts):
    """
    Run validation of all the notebooks

    @param root (string) Path to the root of TELEMAC-MASCARET
    @param bypass (boolean) If True exception are bypassed
    @param timeout (int) Timeout of the notebook (time after which it will stop
    if still running)
    @param update (boolean) If update is true the result of the run will be
    written in the notebook
    @param xcpts (Message) Error handler
    """
    # Run notebook validation
    for dirpath, _, ffiles in walk(path.join(root, 'notebooks')):
        for ffile in ffiles:
            # Skipping jupyter temporary folders
            if '.ipynb' in dirpath:
                continue
            # If we have a notebook
            if '.ipynb' in ffile:
                print(' ~> Running notebook '+ffile+' in '+dirpath)
                try:
                    run_notebook(path.join(dirpath, ffile), timeout,
                                 update_nb=update)
                except Exception as exc:
                    if bypass:
                        # TODO: Update report differently
                        xcpts.add_messages([{'name':ffile,
                                             'msg':str(exc)}])
                    else:
                        raise exc

def set_parser():
    """
    Defining parser for validateTELEMAC.py

    @return (Namespace) Arguments values
    """

    print('\n\nLoading Options and Configurations\n' + 72 * '~' + '\n')
    parser = ArgumentParser( \
        formatter_class=RawDescriptionHelpFormatter,
        description=('''\n
Used to validate the TELEMAC system against a benchmark of test cases for
a certain rank, an integer defined as a multiplication (combination) of prime
numbers as follows:
    - 0: (default value), means that that everything goes.
    - 2: rank 2 or remain integer when divided by 2
    - 3: rank 4 or remain integer when divided by 3
    - 5: rank 5 or remain integer when divided by 5
    - ...
which means that, for instance:
    - 6: can be divided by 2 and 3, therefore will include all test cases of
         rank 2 or 3.
    -210: will include test cases of rank 2, 3, 5 and 7 (2x3x5x7=210)
      '''),
        usage=' (--help for help)\n---------\n      =>  '\
                '%(prog)s module [options] xmlfile(s)\n---------',
        epilog=('''\nexamples:\n---------
1:    => validateTELEMAC.py xmlfile.xml
2:    => validateTELEMAC.py -k 13
---------'''))

    parser = add_runcode_argument(parser)
    parser.add_argument( \
        "-v", "--version", dest="version", default='',
        help="specify the report version number, default is an empty string")
    parser.add_argument( \
        "-m", "--modules", dest="modules", default='',
        help="specify the list modules, default is taken from config file")
    parser.add_argument( \
        "--screen", action="store_true", dest="display", default=False,
        help="specify whether to display on screen or save silently")
    parser.add_argument( \
        "-b", "--bypass", action="store_true", dest="bypass", default=False,
        help="will bypass execution failures and try to carry on "\
              "(final report at the end)")
    # Combine with all filters above, "rank" now controls everything
    # and Jenkins can control "rank"
    parser.add_argument( \
        "-k", "--rank", dest="rank", default='0',
        help="specify the (combination of) rank(s) to be validated "\
              "(default is 0, i.e. all test cases)")
    parser.add_argument( \
        "--valrootdir", dest="val_root", default='',
        help="specify the directory in which to search the validation cases, "\
              "default is taken from config file")
    parser.add_argument( \
        "--run_only", action="store_true", dest="run_only", default=False,
        help="Only do the action type")
    parser.add_argument( \
        "--todos", dest="todos", default='',
        help="filter specific actions from the XML file, "\
              "and will only do these by default")
    parser.add_argument( \
        "--report", dest="report_name", default='',
        help="will create a report summary of with your chosen middle name")
    parser.add_argument( \
        "--clean", action="store_true", dest="cleanup", default=False,
        help="will erase all object, executable, result files "\
              "from subfolders on the selected configs/modules")
    parser.add_argument( \
        "--tags", dest="tags", default='all',
        help=\
         "specify tags (; separated) to run (if an xml file contains the tag"
         " 'tag' it will be run '-tag' will do the opposite), "\
         "default is all of them")
    # Options for notebook
    parser.add_argument(
        "--notebook",
        dest="notebook",
        action="store_true", default=False,
        help="Run validation of notebook")
    parser.add_argument(
        "--notebook-timeout",
        dest="nb_timeout", type=int, default=60000,
        help="Time after whihc the notebook will be killed if still running")
    parser.add_argument(
        "--notebook-update",
        dest="nb_update",
        action="store_true", default=False,
        help="Update notebook file with the runned one")

    parser.add_argument("args", metavar='xml file(s)', nargs='*')
    options = parser.parse_args()

    # Removing quotes
    tmp_tag = options.tags.strip("'\"")
    options.tags = tmp_tag
    # Checking that tags are valid
    for tag in options.tags.split(';'):
        if tag == 'all':
            continue
        # Removing - if in tag
        ttag = tag[1:] if tag[0] == '-' else tag
        if ttag not in TAGS:
            raise TelemacException(\
               "Unknow tag: {tag}\nTags available: {tags}"\
               .format(tag=ttag, tags=';'.join(TAGS)))

    # Replacing all by list of tags
    if 'all' in options.tags.split(';'):
        options.tags = options.tags.replace('all', ';'.join(TAGS))

    return options


def config_corrections(options, cfgname):
    """
    overwrite configuration wiht options arguments

    @param options (Value) List of argparse options
    @param cfgname (string) Name of the configuration

    @return (dict) The configuration info
    """
    CFGS.cfgname = cfgname
    cfg = CFGS.configs[cfgname]
    # still in lower case
    if options.modules != '':
        cfg['modules'] = options.modules.replace(',', ' ')\
                                        .replace(';', ' ')\
                                        .replace('.', ' ')
    cfg['display'] = options.display
    if options.val_root != '':
        cfg['val_root'] = options.val_root
    # parsing for proper naming
    CFGS.compute_vnv_info()
    print('    +> ' + cfgname + ': ' + ', '.join(cfg['VALIDATION'].keys()))
    if options.cleanup:
        cfg['REBUILD'] = 2

    return cfg

def main():
    """
     @brief Main function of validateTELEMAC.
    """
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handles input arguments
    options = set_parser()

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    update_config(options)
    root = CFGS.get_root()
    version = CFGS.configs[CFGS.cfgname].get('version', options.version)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ banners ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    svn_banner(CFGS.get_root())

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    # Checking if symlink is available
    if options.use_link and not check_sym_link(options.use_link):
        raise TelemacException(\
                '\nThe symlink option is only available on Linux systems. '
                'Remove the option and try again')

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Forces not to use any Xwindows backend for Jenkins ~~~~~~~~~~
    if not options.display:
        import matplotlib.pyplot as plt

        plt.switch_backend('agg')
        try:
            from mayavi import mlab
            mlab.options.offscreen = True
        except ImportError:
            pass

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reporting errors ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    xcpts = Messages()

    # ~~~~ Reporting summary ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    reports = Report(options.report_name)

    if options.args != []:
        # Notebook validation
        if options.notebook:
            for nb_file in options.args:
                print('\n\nFocused validation on ' \
                       + nb_file + '\n' + '~' * 72 + '\n')
                run_notebook(nb_file, options.nb_timeout, options.nb_update)
        # Xml validation
        else:
            # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
            # ~~~~ Turning XML / config loops inside out ~~~~~~~~~~~~~~~~~~~~~~~
            print('\n\nScanning XML files and configurations\n'+'~'*72+'\n')
            xmls = {}
            for cfgname in CFGS.configs:
                cfg = config_corrections(options, cfgname)

                for xml_file in options.args:
                    abs_xml_file = path.abspath(xml_file)
                    if not path.isfile(abs_xml_file):
                        raise TelemacException(\
                                '\nNot able to find your XML file: {}\n'
                                ' ... maybe something wrong with '
                                'your command line'.format(abs_xml_file))
                    if not abs_xml_file in xmls:
                        xmls[abs_xml_file] = {}
                    xmls[abs_xml_file][cfgname] = \
                            {'cfg': cfg, 'options': options}

            # ~ Running the XML commands
            for xml_file, xml in xmls.items():
                print('\n\nFocused validation on ' \
                       + xml_file + '\n' + '~' * 72 + '\n')
                run_validation(xml_file, xml, options.report_name, root,
                               version, reports, xcpts, options.bypass,
                               options.run_only)
                # Check if the validation crashed
                if xcpts.not_empty() and not options.bypass:
                    break
    else:
        if options.notebook:
            print('\n\nScanning XML files and configurations\n'+'~'*72+'\n')
            run_validation_notebooks(root, options.bypass, options.nb_timeout,
                                     options.nb_update, xcpts)

        else:
            # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
            # ~~~~ Turning XML / config loops inside out ~~~~~~~~~~~~~~~~~~~~~~~
            print('\n\nScanning XML files and configurations\n'+'~'*72+'\n')
            xmls = {}
            nxmls = 0
            for cfgname in CFGS.configs:
                cfg = config_corrections(options, cfgname)
                # Loop on modules (i.e first layer of folder: examples/*)
                for code_name in cfg['VALIDATION']:
                    xml_keys = cfg['VALIDATION'][code_name]
                    if not code_name in xmls:
                        xmls[code_name] = {}
                    # Loop on examples folder
                    # (i.e. second layer of folder examples/code_name/*)
                    for key in xml_keys:
                        if key != 'path':
                            if not key in xmls[code_name]:
                                xmls[code_name][key] = {}
                            xml_dir = path.join(xml_keys['path'], key)
                            # Loop on xml in folder
                            # (examples/code_name/key/*.xml)
                            for xml_file in xml_keys[key]:
                                xml_path = path.join(xml_dir, xml_file)
                                if not xml_path in xmls[code_name][key]:
                                    xmls[code_name][key][xml_path] = {}
                                nxmls += 1
                                xmls[code_name][key][xml_path][cfgname] = \
                                    {'cfg': cfg, 'options': options}
            nxmls = nxmls // len(CFGS.configs)

            # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
            # ~~~~ Running the XML commands ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            print('\n\nLooping through all XML files ...\n' + '~' * 72 + '\n')
            ixmls = 0
            for code_name in sorted(xmls):
                for key in sorted(xmls[code_name]):
                    for xml_file in sorted(xmls[code_name][key]):
                        ixmls += 1
                        print('\n\nValidation < {}/{} > of {} of module {}'\
                              .format(ixmls, nxmls, key, code_name))
                        print('     XML file: ' + xml_file + '\n' + '~' * 72)

                        xml = xmls[code_name][key][xml_file]
                        run_validation(path.realpath(xml_file), xml,
                                       options.report_name, root, version,
                                       reports, xcpts, options.bypass,
                                       options.run_only)
                        if xcpts.not_empty() and not options.bypass:
                            break

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Writes the Validation Report in a CSV file ~~~~~~~~~~~~~~~~~~~~
    reports.dump()

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Reporting errors ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if xcpts.not_empty():
        print('\n\nHummm ... I could not complete my work.\n'
              '{}\n{}'.format('~' * 72, xcpts.except_messages()))
        sys.exit(1)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    else:
        print('\n\nMy work is done\n\n')
        sys.exit(0)

if __name__ == "__main__":
    main()
