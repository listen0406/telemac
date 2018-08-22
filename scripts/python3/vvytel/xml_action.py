r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
import sys
from os import path, chdir, system
from utils.messages import filter_message
from utils.files import get_file_content, create_directories
from shutil import copy
from argparse import Namespace
from execution.parser_mascaret import scan_xcas
from execution.run_mascaret import create_mascaret_files
from execution.parser_keywords import scan_cas, read_cas, \
                                      get_key_word, set_key_value
from vvytel.telemac_xml_tools import get_dico, set_safe

# _______________________________________________________//          \\
# _______________________________________________________>> ACTION <<
#                                                        \\          //
# for action in xmlRoot.findall("action"):
#if xml_child.tag == "action":
def xml_action(dicos, bypass, dc, do, rank, reports, xcpt, xml_child,
               xml_config, xml_file):
    report = {'type': 'action'}
    report.update(dc.filtrkeys)
    updated = False
    action = xml_child
    # ~~ Step 1. Common checks ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #
    #    - keys
    try:
        target_file = do.add_action(action, rank)
        report.update({\
             'xref': do.active['xref'],
             'updt': False,
             'fail': False,
             'warn': False,
             'rank': do.active['rank'],
             'value': 0,
             'title': 'This was ignored'})
    except Exception as excpt:
        xcpt.append(filter_message({\
             'name': 'run_xml',
             'msg': 'add todo to the list'}, excpt, bypass))
        return None, None
    #    - driving files
    one_found = False
    if path.isfile(path.join(do.active['path'], target_file)):
        one_found = True
    for ddir in sys.path:
        if path.isfile(path.join(ddir, target_file)):
            one_found = True
    if not one_found:
        raise Exception([{\
             'name': 'run_xml',
             'msg': 'could not find your target file' + target_file}])
    #    - configurations
    one_found = False
    for cfgname in xml_config:
        # TODO: parsing ranges of configurations
        if "config" in do.active.keys() and not one_found:
            cfg_found = True
            for cfg in do.active["config"].split(','):
                cfg_found = cfg_found and (cfg in cfgname)
            if cfg_found:
                one_found = True
                do.active["config"] = cfgname
            else:
                continue
        else:
            one_found = True
    if not one_found:
        raise Exception([{\
             'name': 'run_xml',
             'msg': 'could not find the specified configuration made up '\
                    'of the following string(s) ' + do.active["config"] + \
                    ' on your system.\n        ... do check action ' + \
                    do.active['xref'] + ' within ' + \
                    path.basename(xml_file)}])
    # ~~ Step 2. Loop over configurations ~~~~~~~~~~~~~~~~~~~~
    for cfgname in xml_config:
        cfg = xml_config[cfgname]['cfg']
        if "config" in do.active.keys():
            if do.active["config"] not in cfgname:
                continue
        do.add_cfg(cfgname, cfg)
        # ~~> Create the safe
        create_directories(do.active['safe'])
        # ~~ Step 3a. Deals with TELEMAC launchers ~~~~~~~~~~~~~
        if do.active["code"] == 'mascaret':
            do.availacts = "run"
            doable = xml_config[cfgname]['options'].todos
            if doable == '':
                doable = do.active["do"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            if "run" in doable.split(';'):
                mascfiles = []
                mascfiles = scan_xcas(path.join(\
                        do.active['path'], do.active['target']))
                for mascfile in mascfiles:
                    copy(path.join(do.active['path'], mascfile),
                         path.join(do.active['safe'], mascfile))
                copy(path.join(do.active['path'], do.active['target']),
                     path.join(do.active['safe'], do.active['target']))
                chdir(do.active['safe'])
                create_mascaret_files(cfg, do.active['target'])
                mascaretexe = path.join(\
                        cfg['root'], 'builds', cfgname, 'bin',\
                        'mascaret'+cfg['SYSTEM']['sfx_exe'])+\
                        ' FichierCas.txt'
                try:
                    updated = system(mascaretexe)
                except OSError as excpt:
                    xcpt.append(filter_message({\
                         'name': 'runmascaret',
                         'msg': '    +> run'}, excpt, bypass))
        elif do.active["code"] in cfg['MODULES']:
            do.availacts = "translate;run;compile;princi"
            # ~~> Manage target_file and other inputs
            cas_file = path.join(do.active['path'], target_file)
            # ~~> Parse DICO File and its IO Files default (only once)
            dico_file = get_dico(cfg, do.active["code"], dicos)
            do.update_cfg({'dico': dico_file})
            dico = dicos[dico_file]['dico']
            frgb = dicos[dico_file]['frgb']
            cas = read_cas(scan_cas(get_file_content(cas_file)), dico, frgb)
            # ~~> Parse user defined keywords
            if do.active['set'] != '':
                for iset in do.active['set'].split('|'):
                    key, val = scan_cas(iset)[1]
                    cas = set_key_value(key[0], cas, frgb, ';'.join(val[0]))
            # ~~> Parse other special keys
            if do.active["ncsize"] != '':
                cas = set_key_value('PROCESSEURS PARALLELES', cas, frgb,
                                    int(do.active["ncsize"]))
            do.update_cfg({'cas': cas})
            idico = dicos[dico_file]['input']
            odico = dicos[dico_file]['output']
            # ~~> Define config-split storage
            sortie_files, in_files, out_files = \
                    set_safe(cas_file, cas, idico, odico, do.active['safe'])
            if sortie_files != []:
                do.update_cfg({'sortie': sortie_files})
            do.update_cfg({'input': in_files})
            do.update_cfg({'output': out_files})
            # ~~> Case of coupling
            cplages, defaut = get_key_word('COUPLING WITH', cas, dico, frgb)
            links = {}
            for cplage in cplages:
                for mod in cfg['MODULES']:
                    if mod in cplage.lower():
                        # ~~> Extract the CAS File name
                        keyword = mod.upper() + ' STEERING FILE'
                        cas_file_plage, defaut = get_key_word(keyword, cas,\
                                                          dico, frgb)
                        if cas_file_plage == []:
                            cas_file_plage = defaut[0]
                        else:
                            cas_file_plage = cas_file_plage[0].strip("'\"")
                        cas_file_plage = path.join(path.dirname(cas_file),\
                                                 cas_file_plage)
                        if not path.isfile(cas_file_plage):
                            raise Exception([{\
                                 'name': 'run_cas',
                                 'msg': 'missing coupling CAS file for {}: {}'\
                                          .format(mod, cas_file_plage)}])
                        # ~~> Read the DICO File
                        dico_file_plage = get_dico(cfg, mod, dicos)
                        dico_plage = dicos[dico_file_plage]['dico']
                        frgb_plage = dicos[dico_file_plage]['frgb']
                        # ~~> Read the coupled CAS File
                        cas_plage = read_cas(\
                                scan_cas(get_file_content(cas_file_plage)),\
                                dico_plage, frgb_plage)
                        # ~~> Fill-in the safe
                        idico_plage = dicos[dico_file_plage]['input']
                        odico_plage = dicos[dico_file_plage]['output']
                        sortie_plage, in_files_plage, out_files_plage = \
                                  set_safe(cas_file_plage, cas_plage,\
                                          idico_plage, odico_plage,\
                                          do.active['safe'])
                        links.update({mod: {}})
                        links[mod].update({\
                                  'code': mod,
                                  'target': path.basename(cas_file_plage),
                                  'cas': cas_plage,
                                  'frgb': frgb_plage,
                                  'dico': dico_file_plage,
                                  'in_files': in_files_plage,
                                  'out_files': out_files_plage,
                                  'sortie': sortie_plage})
                        if sortie_plage != []:
                            links[mod].update({'sortie': sortie_plage})
            if links != {}:
                do.update_cfg({"links": links})
            # ~~> Complete all actions
            # options.todos takes: translate;run;compile and none
            doable = xml_config[cfgname]['options'].todos
            if doable == '':
                doable = do.active["do"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            # ~~> Action type A. Translate the CAS file
            if "translate" in doable.split(';'):
                try:
                    # - exchange keywords between dictionaries
                    do.translate_cas(cfg['REBUILD'], dicos)
                    # updated = do.translate_cas(cfg['REBUILD'])
                except Exception as excpt:
                    xcpt.append(filter_message({\
                         'name': 'run_xml',
                         'msg': '    +> translate'}, excpt, bypass))
            # ~~> Action type B. Analysis of the CAS file
            # TODO:
            # - comparison with DEFAULT values of the DICTIONARY
            # if "cas" in doable.split(';'):
            # - comparison of dictionnaries betwen configurations
            # if "dico" in doable.split(';'):
            # ~~> Action type C. Analysis of the PRINCI file
            if "princi" in doable.split(';'):
                # - comparison with standard source files
#                specs = Values()
                specs = Namespace()
                specs.unified = False
                specs.ndiff = False
                specs.html = True
                specs.ablines = True
                specs.context = False
                do.diff_princi(specs, cfg, cfg['REBUILD'], dicos)
                # updated = do.diff_princi(specs,cfg,cfg['REBUILD'])
            # TODO: - comparison of subroutines between action items
            # ~~> Action type E. Running CAS files
            if "run" in doable.split(';'):
                try:
                    updated = do.run_cas(xml_config[cfgname]['options'],\
                                        cfg, cfg['REBUILD'])
                except Exception as excpt:
                    xcpt.append(filter_message({\
                         'name': 'run_xml',
                         'msg': '    +> run'}, excpt, bypass))
        # ~~ Step 3b. Deals with execute launchers ~~~~~~~~~~~~~
        elif do.active["code"] == 'exec':
            do.availacts = "exec"
            # ~~> Complete all actions
            # options.todos takes: exec and none
            doable = xml_config[cfgname]['options'].todos
            if doable == '':
                doable = do.active["code"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            # ~~> Action type E. Running exec
            if "exec" in doable.split(';'):
                try:
                    # - simply run the exec as stated
                    updated = do.run_command(cfg['REBUILD'])
                except Exception as excpt:
                    xcpt.append(filter_message({\
                         'name': 'run_xml::run_command',
                         'msg': '    +> ' + do.active["do"]}, excpt, bypass))
    if updated:
        report.update({'updt': updated, 'title': 'My work is done'})
    if xcpt != []:
        raise Exception({\
              'name': 'run_xml',
              'msg': 'looking at actions in xml_file: ' + xml_file,
              'tree': xcpt})
    one_found = False
    for i in range(len(reports)):
        # /!\ You are sure there is one xref (?)
        if reports[i]['xref'] == report['xref']:
            reports[i] = report
            one_found = True
    if not one_found:
        reports.append(report)
    return reports, xcpt
