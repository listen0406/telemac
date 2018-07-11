r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
import sys
from os import path, chdir, system
from utils.messages import filterMessage
from utils.files import getFileContent, createDirectories
from shutil import copy
from argparse import Namespace
from execution.parserMASCARET import scan_xcas
from execution.run_mascaret import createMascaretFiles
from execution.parserKeywords import scanCAS, readCAS, getCASLang, getKeyWord, \
                                     setKeyValue
from VVyTel.telemac_xml_tools import getDICO, setSafe

# _______________________________________________________//          \\
# _______________________________________________________>> ACTION <<
#                                                        \\          //
# for action in xmlRoot.findall("action"):
#if xmlChild.tag == "action":
def xml_action(DICOS, bypass, dc, do, rank, reports, xcpt, xmlChild,
               xmlConfig, xmlFile):
    report = {'type': 'action'}
    report.update(dc.filtrkeys)
    updated = False
    action = xmlChild
    # ~~ Step 1. Common checks ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #
    #    - keys
    try:
        targetFile = do.addAction(action, rank)
        report.update({\
             'xref': do.active['xref'],
             'updt': False,
             'fail': False,
             'warn': False,
             'rank': do.active['rank'],
             'value': 0,
             'title': 'This was ignored'})
    except Exception as e:
        xcpt.append(filterMessage({\
             'name': 'runXML',
             'msg': 'add todo to the list'}, e, bypass))
#        continue  # bypass rest of the loop
        return
    #    - driving files
    oneFound = False
    if path.isfile(path.join(do.active['path'], targetFile)):
        oneFound = True
    for d in sys.path:
        if path.isfile(path.join(d, targetFile)):
            oneFound = True
    if not oneFound:
        raise Exception([{\
             'name': 'runXML',
             'msg': 'could not find your target file' + targetFile}])
        # continue     # bypass rest of the loop
    #    - configurations
    oneFound = False
    for cfgname in xmlConfig:
        # TODO: parsing ranges of configurations
        if "config" in do.active.keys() and not oneFound:
            cfgFound = True
            for c in do.active["config"].split(','):
                cfgFound = cfgFound and (c in cfgname)
            if cfgFound:
                oneFound = True
                do.active["config"] = cfgname
            else:
                continue
        else:
            oneFound = True
    if not oneFound:
        raise Exception([{\
             'name': 'runXML',
             'msg': 'could not find the specified configuration made up '\
                        'of the following string(s) ' + do.active["config"] + \
                        ' on your system.\n        ... do check action ' + \
                        do.active['xref'] + ' within ' + \
                        path.basename(xmlFile)}])
    # ~~ Step 2. Loop over configurations ~~~~~~~~~~~~~~~~~~~~
    for cfgname in xmlConfig:
        cfg = xmlConfig[cfgname]['cfg']
        if "config" in do.active.keys():
            if do.active["config"] not in cfgname:
                continue
        # if not do.addCFG(cfgname,cfg): continue
        # oneFound = True
        do.addCFG(cfgname, cfg)
        # ~~> Temper with rank but still gather intelligence
        # dodo = True
        # rankdo = do.active['rank']
        # rankdont = xmlConfig[cfgname]['options'].rank
        # if rankdont == 1: dodo = False
        # if gcd(rankdont,rankdo) == 1: dodo = False
        # do.updateCFG({'dodo':dodo})
        # ~~> Create the safe
        createDirectories(do.active['safe'])
        # ~~ Step 3a. Deals with TELEMAC launchers ~~~~~~~~~~~~~
        if do.active["code"] == 'mascaret':
            do.availacts = "run"
            doable = xmlConfig[cfgname]['options'].todos
            if doable == '':
                doable = do.active["do"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            if "run" in doable.split(';'):
                mascfile = []
                mascfile = scan_xcas(path.join(\
                        do.active['path'], do.active['target']))
                for mf in mascfile:
                    copy(path.join(do.active['path'], mf),
                         path.join(do.active['safe'], mf))
                copy(path.join(do.active['path'], do.active['target']),
                     path.join(do.active['safe'], do.active['target']))
                chdir(do.active['safe'])
                createMascaretFiles(cfg, do.active['target'])
                mascaretexe = path.join(\
                        cfg['root'], 'builds', cfgname, 'bin',\
                        'mascaret'+cfg['SYSTEM']['sfx_exe'])+\
                        ' FichierCas.txt'
                try:
                    updated = system(mascaretexe)
                except Exception as e:
                    xcpt.append(filterMessage({\
                         'name': 'runmascaret',
                         'msg': '    +> run'}, e, bypass))
        elif do.active["code"] in cfg['MODULES']:
            do.availacts = "translate;run;compile;princi"
            # ~~> Manage targetFile and other inputs
            casFile = path.join(do.active['path'], targetFile)
            # ~~> Parse DICO File and its IO Files default (only once)
            dicoFile = getDICO(cfg, do.active["code"], DICOS)
            do.updateCFG({'dico': dicoFile})
            dico = DICOS[dicoFile]['dico']
            frgb = DICOS[dicoFile]['frgb']
            cas = readCAS(scanCAS(getFileContent(casFile)), dico, frgb)
#            _ = getCASLang(cas, frgb)
            # ~~> Parse user defined keywords
            if do.active['set'] != '':
                for iset in do.active['set'].split('|'):
                    kw, val = scanCAS(iset)[1]
                    cas = setKeyValue(kw[0], cas, frgb, ';'.join(val[0]))
            # ~~> Parse other special keys
            if do.active["ncsize"] != '':
                cas = setKeyValue('PROCESSEURS PARALLELES', cas, frgb,
                                  int(do.active["ncsize"]))
            do.updateCFG({'cas': cas})
            idico = DICOS[dicoFile]['input']
            odico = DICOS[dicoFile]['output']
            # ~~> Define config-split storage
            # TODO: look at relative paths
            sortieFiles, iFS, oFS = setSafe(casFile, cas, idico, odico,\
                                            do.active['safe'])
            if sortieFiles != []:
                do.updateCFG({'sortie': sortieFiles})
            do.updateCFG({'input': iFS})
            do.updateCFG({'output': oFS})
            # ~~> Case of coupling
            cplages, defaut = getKeyWord('COUPLING WITH', cas, dico, frgb)
            links = {}
            for cplage in cplages:
                for mod in cfg['MODULES']:
                    if mod in cplage.lower():
                        # ~~> Extract the CAS File name
                        keyword = mod.upper() + ' STEERING FILE'
                        casFilePlage, defaut = getKeyWord(keyword, cas,\
                                                          dico, frgb)
                        if casFilePlage == []:
                            casFilePlage = defaut[0]
                        else:
                            casFilePlage = casFilePlage[0].strip("'\"")
                        casFilePlage = path.join(path.dirname(casFile),\
                                                 casFilePlage)
                        if not path.isfile(casFilePlage):
                            raise Exception([{\
                                 'name': 'runCAS',
                                 'msg': 'missing coupling CAS file for {}: {}'\
                                          .format(mod, casFilePlage)}])
                        # ~~> Read the DICO File
                        dicoFilePlage = getDICO(cfg, mod, DICOS)
                        dicoPlage = DICOS[dicoFilePlage]['dico']
                        frgbPlage = DICOS[dicoFilePlage]['frgb']
                        # ~~> Read the coupled CAS File
                        casPlage = readCAS(\
                                scanCAS(getFileContent(casFilePlage)),\
                                dicoPlage, frgbPlage)
                        # ~~> Fill-in the safe
                        idicoPlage = DICOS[dicoFilePlage]['input']
                        odicoPlage = DICOS[dicoFilePlage]['output']
                        # TODO: look at relative paths
                        sortiePlage, iFSPlage, oFSPlage = \
                                  setSafe(casFilePlage, casPlage,\
                                          idicoPlage, odicoPlage,\
                                          do.active['safe'])
                        links.update({mod: {}})
                        links[mod].update({\
                                  'code': mod,
                                  'target': path.basename(casFilePlage),
                                  'cas': casPlage,
                                  'frgb': frgbPlage,
                                  'dico': dicoFilePlage,
                                  'iFS': iFSPlage,
                                  'oFS': oFSPlage,
                                  'sortie': sortiePlage})
                        if sortiePlage != []:
                            links[mod].update({'sortie': sortiePlage})
            if links != {}:
                do.updateCFG({"links": links})
            # ~~> Complete all actions
            # options.todos takes: translate;run;compile and none
            doable = xmlConfig[cfgname]['options'].todos
            if doable == '':
                doable = do.active["do"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            # ~~> Action type A. Translate the CAS file
            if "translate" in doable.split(';'):
                try:
                    # - exchange keywords between dictionaries
                    do.translateCAS(cfg['REBUILD'], DICOS)
                    # updated = do.translateCAS(cfg['REBUILD'])
                except Exception as e:
                    xcpt.append(filterMessage({\
                         'name': 'runXML',
                         'msg': '    +> translate'}, e, bypass))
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
                do.diffPRINCI(specs, cfg, cfg['REBUILD'], DICOS)
                # updated = do.diffPRINCI(specs,cfg,cfg['REBUILD'])
            # TODO: - comparison of subroutines between action items
            # ~~> Action type E. Running CAS files
            if "run" in doable.split(';'):
                try:
                    updated = do.runCAS(xmlConfig[cfgname]['options'],\
                                        cfg, cfg['REBUILD'])
                except Exception as e:
                    xcpt.append(filterMessage({\
                         'name': 'runXML',
                         'msg': '    +> run'}, e, bypass))
        # ~~ Step 3b. Deals with execute launchers ~~~~~~~~~~~~~
        elif do.active["code"] == 'exec':
            do.availacts = "exec"
            # ~~> Complete all actions
            # options.todos takes: exec and none
            doable = xmlConfig[cfgname]['options'].todos
            if doable == '':
                doable = do.active["code"]
            if doable == '' or doable == 'all':
                doable = do.availacts
            # ~~> Action type E. Running exec
            if "exec" in doable.split(';'):
                try:
                    # - simply run the exec as stated
                    updated = do.runCommand(cfg['REBUILD'])
                except Exception as e:
                    xcpt.append(filterMessage({\
                         'name': 'runXML::runCommand',
                         'msg': '    +> ' + do.active["do"]}, e, bypass))
    if updated:
        report.update({'updt': updated, 'title': 'My work is done'})
    if xcpt != []:
        raise Exception({\
              'name': 'runXML',
              'msg': 'looking at actions in xmlFile: ' + xmlFile,
              'tree': xcpt})
    oneFound = False
    for i in range(len(reports)):
        # /!\ You are sure there is one xref (?)
        if reports[i]['xref'] == report['xref']:
            reports[i] = report
            oneFound = True
    if not oneFound:
        reports.append(report)
    return reports, xcpt
