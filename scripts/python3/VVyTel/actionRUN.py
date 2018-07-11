r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# -*- coding: utf-8 -*-
import re, sys
from os import walk, path, remove, listdir, chdir
from copy import deepcopy
from argparse import Namespace
from socket import gethostname
from VVyTel.telemac_xml_tools import findTargets
from execution.run import runCAS
from execution.process import processExecutable
from VVyTel.ACTION import ACTION
from utils.files import matchSafe, moveFile, copyFile, getFileContent, \
                        putFileContent, addFileContent, diffTextFiles
from utils.messages import filterMessage, MESSAGES
from compilation.parserFortran import getPrincipalWrapNames, \
                                      filterPrincipalWrapNames
from execution.parserKeywords import getKeyWord
from postel.parser_output import get_latest_output_files
###############################################################################
# DICOS is defined in the main script!!!
# _____                      ____________________________________________
# ____/ Keyword parse  /___________________________________________/
#
key_comment = re.compile(r"(?P<before>([^'/]*'[^']*'[^'/]*|[^/]*)*){1}(?P<after>.*)", re.I)
key_none = re.compile(r'\s*(?P<key>&\w*)\s+(?P<after>.*)', re.I)
key_equals = re.compile(r'(?P<key>[^=:]*)(?P<after>.*)', re.I)
val_equals = re.compile(r"[=:;]\s*(?P<val>('.*?'|[^\s;']*))\s*(?P<after>.*)", re.I)
###############################################################################
class actionRUN(ACTION):
    """
    actionRUN is to do with the modules of the TELEMAC system and
        other execution (pre- and post-processes).
        . It understands what a PRINCI and what a CAS file and will do
        the necessary steps to run modules accordingly.
        . It includes specific methods to do with CAS and PRINCI
        . It will organise the tranfer of files (inputs and outputs)
    """
    availkeys = deepcopy(ACTION.availkeys)
    availkeys.update({'dico': '', "ncsize": '', "code": ''})
###############################################################################
    def __init__(self, xmlFile, title='', bypass=True):
        """
        Initialize variables.
        """
        ACTION.__init__(self, title, bypass)
        # those you reset
        self.path = path.dirname(xmlFile)
       # those you need to see in the XML file
        self.active["target"] = None
        self.active["code"] = None
        self.active["xref"] = None
        self.active["do"] = None
        self.code = None
###############################################################################
    def addAction(self, actions, rank=''):
        """
        Adds actions defined in input.
        """
        target = ACTION.addAction(self, actions, rank)
        self.active['path'] = self.path
        self.code = self.active["code"]
        return target
###############################################################################
    def addCFG(self, cfgname, cfg):
        """
        Adds configuration name.
        """
        if not (self.active["code"] == 'exec' or \
                  self.active["code"] in cfg['MODULES']):
            raise Exception('... do not know about: {} in '
                      'configuration: {}'.format(self.active["code"],
                                                 cfgname))

        ACTION.addCFG(self, cfgname, cfg)
        ACTION.updateCFG(self, {\
                  "links": {},
                  'code': self.active["code"],
                  'deprefs': self.active['deprefs'],
                  'outrefs': self.active['outrefs']})
###############################################################################
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #                      CAS related Methods
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~ todo: difference of CAS file with default keys ~~~~~~~~~~~~~
    def diffCAS(self):
        """
        """
        updated = False
        return updated
###############################################################################
    #copied from parsers.parserKeywords.translateCAS
    def transCAS(self, cas, frgb):
        """
        Original function from parsers.parserKeywords.
        Translation of CAS file between FR and GB.
        Outputs both versions.
        """
        casLines = getFileContent(cas)
        core = []
        for i in range(len(casLines)):
            # ~~> scan through to remove all comments
            casLines[i] = casLines[i].replace('"""', "'''").replace('"', "'")
            proc = re.match(key_comment, casLines[i]+'/')
            head = proc.group('before').strip()
            core.append(head)
        casStream = ' '.join(core)
        frLines = []
        gbLines = []
        for i in range(len(casLines)):
            # ~~> split comments
            casLines[i] = casLines[i].replace('"""', "'''").replace('"', "'")
            proc = re.match(key_comment, casLines[i]+'/')
            head = proc.group('before').strip()
            tail = proc.group('after').rstrip('/').strip()  # /!\ is not translated
            # ~~ special keys starting with '&'
            p = re.match(key_none, head+' ')
            if p:
                head = ''
                tail = casLines[i].strip()
            frline = head
            gbline = head
            if head != '' and casStream == '':
                raise Exception([{\
                        'name':'translateCAS',\
                        'msg':'could not translate this cas file after the line:\n'+\
                        head}])
            # ~~> this is a must for multiple keywords on one line
            while casStream != '':
                proc = re.match(key_equals, casStream)
                if not proc:
                    raise Exception([\
                         {'name':'scanCAS',
                          'msg':'... hmmm, did not see this one coming ...\n    '\
                          'around there :'+casStream[:100]}])
                kw = proc.group('key').strip()
                if kw not in head:
                    break  # move on to next line
                # ~~> translate the keyword
                head = head.replace(kw, '', 1)
                if kw.upper() in frgb['GB']:
                    frline = frline.replace(kw, frgb['GB'][kw], 1)
                if kw.upper() in frgb['FR']:
                    gbline = gbline.replace(kw, frgb['FR'][kw], 1)
                # ~~> look for less obvious keywords
                casStream = proc.group('after')    # still hold the separator
                proc = re.match(val_equals, casStream)
                if not proc:
                    raise Exception([{\
                            'name':'translateCAS',\
                            'msg':'no value to keyword: '+kw}])
                while proc:
                    casStream = proc.group('after')    # still hold the separator
                    proc = re.match(val_equals, casStream)
            # final append
            if frline != '':
                frline = ' ' + frline
            frLines.append(frline + tail)
            if gbline != '':
                gbline = ' ' + gbline
            gbLines.append(gbline + tail)
        # ~~ print FR and GB versions of the CAS file
        putFileContent(cas+'.fr', frLines)
        putFileContent(cas+'.gb', gbLines)
        return cas+'.fr', cas+'.gb'
###############################################################################
    # ~~ Translate the CAS file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    def translateCAS(self, rebuild, DICOS):
        """
        Function calling transCAS.
        """
        updated = False
        if not "translate" in self.availacts.split(';'):
            return updated
        xref = self.active["xref"]
        cfgname = self.active['cfg']
        active = self.dids[xref][cfgname]
        # ~~> principal CAS file
        casFile = path.join(active['path'], active["target"])
        oneup = path.dirname(active['safe'])  # copied one level up
        if matchSafe(casFile, active["target"] + '.??', oneup, rebuild):
            print('        ~> translate cas file: ' + active["target"])
            # /!\ removes comments at end of lines
            casfr, casgb = self.transCAS(casFile, DICOS[active['dico']]['frgb'])
            moveFile(casfr, oneup)
            moveFile(casgb, oneup)
        # ~~> associated CAS files
        for mod in active["links"]:
            link = active["links"][mod]
            casFile = path.join(active['path'], link['target'])
            if matchSafe(casFile, link['target'] + '.??', oneup, rebuild):
                print('        ~> translate cas file: ' + link['target'])
                # /!\ removes comments at end of lines
                casfr, casgb = self.transCAS(casFile, DICOS[link['dico']]['frgb'])
                moveFile(casfr, oneup)
                moveFile(casgb, oneup)
                updated = True
        return updated
###############################################################################
    def runCAS(self, options, cfg, rebuild):
        """
        Runs the CAS file.
        """
        updated = False
        if not "run" in self.availacts.split(';'):
            return updated
        # ~~> prepare dependencies
        for oFile in self.active["deprefs"]:
            if oFile in self.dids:
                if self.active['cfg'] in self.dids[oFile]:
                    layer = findTargets(self.dids[oFile][self.active['cfg']],
                                        self.active["deprefs"][oFile])
                    if layer != []:
                        if path.isfile(layer[0][0]):
                            try:
                                copyFile(layer[0][0], self.active['safe'])
                            except Exception as e:
                                raise Exception([filterMessage({\
                                        'name': 'runCommand',\
                                        'msg': 'I can see your input file ' + \
                                        layer[0][0] + 'but cannot copy it'},\
                                                  e, True)])
                        else:
                            raise Exception([{\
                                'name': 'runCommand',
                                'msg': 'could not find reference to the dependant: '+ \
                                layer[0][0]}])
                else:
                    raise Exception([{\
                         'name': 'runCommand',
                         'msg': 'could not find the configuration ' + \
                         self.active['cfg'] + 'for the dependant: ' + oFile}])
            else:
                if self.active["where"] != '':
                    if path.exists(path.join(self.active["where"], oFile)):
                        copyFile(path.join(self.active["where"], oFile),
                                 self.active['safe'])
                elif path.exists(path.join(self.path, oFile)):
                    copyFile(path.join(self.path, oFile), self.active['safe'])
                else:
                    raise Exception(\
                        [{'name': 'runCommand',
                          'msg': 'could not find reference to the dependant: ' + \
                          oFile}])
        # ~~> associated secondary inputs
        for xref in self.active["deprefs"]:
            if xref in self.dids.keys():
                cfgname = self.active['cfg']
                if cfgname in self.dids[xref]:
                    active = self.dids[xref][cfgname]
                    if self.active["deprefs"][xref].lower() == "sortie":
                        if path.isfile(active["sortie"]):
                            copyFile(active["sortie"], self.active['safe'])
                        else:
                            raise Exception([{\
                                  'name': 'runCommand',
                                  'msg': 'could not find reference to the sortie: ' + \
                                  active["sortie"]}])
                    elif self.active["deprefs"][xref] in active["outrefs"]:
                        if path.exists(path.join(active['safe'],\
                              active["outrefs"][self.active["deprefs"][xref]])):
                            try:
                                copyFile(path.join(\
                                        active['safe'],\
                                        active["outrefs"][self.active["deprefs"][xref]]),\
                                         self.active['safe'])
                            except Exception as e:
                                raise Exception([filterMessage({\
                                     'name': 'runCommand',
                                     'msg': 'I can see your file ' + \
                                     self.active["deprefs"][xref] + \
                                     'but cannot copy it'}, e, True)])
                        else:
                            raise Exception([{\
                                    'name': 'runCommand',
                                    'msg': 'I cannot see your output file ' + \
                                    self.active["deprefs"][xref]}])
                    else:
                        layer = []
                        for oFile in active["output"]:
                            layer = findTargets(active, self.active["deprefs"][xref])
                            if layer != []:
                                if path.isfile(layer[0][0]):
                                    try:
                                        copyFile(layer[0][0], self.active['safe'])
                                    except Exception as e:
                                        raise Exception([filterMessage({\
                                                'name': 'runCommand',\
                                                'msg': 'I can see your input file ' +\
                                                layer[0][0] + 'but cannot copy it'},\
                                                        e, True)])
                                else:
                                    raise Exception([{\
                                            'name': 'runCommand',
                                            'msg': 'could not find reference to the '\
                                            'dependant: ' + layer[0][0]}])
                        for mod in active["links"]:
                            for _ in active["links"][mod]["oFS"]:
                                layer = findTargets({\
                                        'code': mod,\
                                        'output':active["links"][mod]["oFS"]},\
                                                    self.active["deprefs"][xref])
                                if layer != []:
                                    if path.isfile(layer[0][0]):
                                        try:
                                            copyFile(layer[0][0], self.active['safe'])
                                        except Exception as e:
                                            raise Exception([filterMessage({\
                                                    'name': 'runCommand',\
                                                    'msg': 'I can see your input file ' +\
                                                    layer[0][0] + 'but cannot copy it'},\
                                                             e, True)])
                                    else:
                                        raise Exception([{\
                                            'name': 'runCommand',
                                            'msg': 'could not find reference to the '\
                                            'dependant: ' + layer[0][0]}])
                        if layer == []:
                            raise Exception([{\
                                    'name': 'runCommand',\
                                    'msg': 'could not find reference to the linked file: ' +\
                                    self.active["deprefs"][xref]}])
        # ~~> prepare options as if run from command line
        #specs = Values()
        #replaces optparse.Values()
        specs = Namespace()
        specs.configName = options.configName
        specs.configFile = options.configFile
        specs.sortieFile = True
        specs.tmpdirectory = True
        specs.rootDir = options.rootDir
        specs.wDir = options.wDir
        specs.compileonly = False
        specs.nozip = False
        if options.hosts != '':
            specs.hosts = options.hosts
        else:
            specs.hosts = gethostname().split('.')[0]
        specs.split = options.split
        specs.run = options.run
        specs.merge = options.merge
        specs.jobname = options.jobname
        specs.hpc_queue = options.hpc_queue
        specs.walltime = options.walltime
        specs.email = options.email
        specs.mpi = options.mpi
        if options.ncsize != '' and self.active["ncsize"] != '':
            self.active["ncsize"] = options.ncsize
        specs.ncsize = self.active["ncsize"]
        specs.nctile = ''  # default but should not be used for validation
        specs.ncnode = ''  # default but should not be used for validation
        specs.bypass = self.bypass
        specs.use_link = options.use_link
        # ~~> check on sorties and run
        casFile = path.join(self.active['path'], self.active["target"])
        sacFile = path.join(self.active['safe'], self.active["target"])
        sortieFiles = get_latest_output_files(sacFile)
        outputs = self.dids[self.active["xref"]][self.active['cfg']]['output']
        if matchSafe(casFile, self.active["target"] + '_*??h??min??s*.sortie',
                     self.active['safe'], rebuild):
            print('      +> running cas file: ' + self.active["target"])
            for k in outputs:
                # In case k is read and write
                if 'LIT' in k[2]:
                    continue
                matchSafe('', path.basename(k[1][0]), self.active['safe'], 2)
            try:
                sortieFiles = runCAS(self.active['cfg'], cfg,
                                     self.active["code"], [sacFile], specs)
                updated = True
            except Exception as e:
                # only one item here
                raise Exception([filterMessage({'name': 'ACTION::runCAS'},
                                               e, self.bypass)])
        if sortieFiles != []:
            self.updateCFG({'sortie': sortieFiles})
        # ~~> associated secondary outputs
        for o in self.active["outrefs"]:
            oFile = self.active["outrefs"][o]
            if path.exists(path.join(self.active['safe'], oFile)):
                try:
                    copyFile(path.join(self.active['safe'], oFile),
                             path.join(self.active['path'], self.active["xref"]))
                except Exception as e:
                    raise Exception([filterMessage({\
                            'name': 'runCommand',\
                            'msg': 'I can see your file ' + oFile +\
                            ' but cannot copy it'},\
                                     e, True)])
            else:
                raise Exception([{\
                        'name': 'runCommand',\
                        'msg': 'I cannot see your output file ' + oFile +\
                        ' from within action reference ' +\
                        self.active["xref"]}])
        print('\n\n... this work is done (I mean I have dealt with reference ' + \
                self.active["xref"] + ')\n\n')
        return updated
###############################################################################
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #                   PRINCI related Methods
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    def diffPRINCI(self, options, cfg, rebuild, DICOS):
        """
        Highlights user PRINCI differences.
        Runs the action "princi" which will create an html containing
        the difference between a user fortran and its version in the sources

        @param options ??
        @param cfg Configuration information
        @param rebuild ??
        """
        updated = False
        if not "princi" in self.availacts.split(';'):
            return updated
        xref = self.active["xref"]
        cfgname = self.active['cfg']
        active = self.dids[xref][cfgname]
        oneup = path.dirname(active['safe'])  # copied one level up
        # ~~> principal PRINCI file
        value, _ = getKeyWord('FICHIER FORTRAN', active['cas'],\
                              DICOS[active['dico']]['dico'],\
                              DICOS[active['dico']]['frgb'])
        princiFile = ''
        if value != []:
            princiFile = path.join(active['path'], value[0].strip("'\""))
            if path.isfile(princiFile):
                htmlFile = path.join(oneup, path.splitext(\
                                     path.basename(princiFile))[0] + '.html')
                if matchSafe(htmlFile, path.basename(htmlFile), oneup, rebuild):
                    # ~~> Scans the principal user PRINCI file
                    print('        ~> scanning your PRINCI file: ' + \
                            path.basename(princiFile))
                    pFiles = getPrincipalWrapNames(princiFile)
                    if pFiles == []:
                        raise Exception([{\
                          'name': 'ACTION::diffPRINCI',
                          'msg': 'I could not recognised entities in your PRINCI: '+\
                          princiFile}])
                    else:
                        print('          +> found:')
                        for _, pFile in pFiles:
                            print('              - ' + pFile)
                    # ~~> Scans the entire system
                    oFiles = {}
                    for mod in cfg['MODULES']:
                        dirpath, _, filenames = \
                                next(walk(cfg['MODULES'][mod]['path']))
                        for fle in filenames:
                            n, e = path.splitext(fle)
                            # Only looking for fortran files
                            if e.lower() not in ['.f', '.f90']:
                                continue
                            for _, pFile in pFiles:
                                if pFile.lower() == n:
                                    oFiles.update(filterPrincipalWrapNames(\
                                          [pFile], [path.join(dirpath, fle)]))
                    if oFiles == {}:
                        print('/!\\ warning: could not relate the following in '\
                                'your PRINCI with the system: ' + princiFile)
                        for oFile in oFiles:
                            print('              x ' + oFile)
                    else:
                        print('          +> found:')
                        for oFile in oFiles:
                            print('              - ' + oFile)
                    # ~~> Save temporarily for subsequent difference
                    princiName, princiExt = path.splitext(path.basename(princiFile))
                    oriFile = path.join(oneup, cfgname, princiName + \
                                        '.original' + princiExt)
                    putFileContent(oriFile, [])
                    for _, p in pFiles:
                        if p in oFiles:
                            addFileContent(oriFile, getFileContent(oFiles[p]))
                    # ~~> Process difference and write output into an HTML file
                    diff = diffTextFiles(oriFile, princiFile, options)
                    remove(oriFile)
                    with open(htmlFile, 'w', encoding='utf-8') as of:
                        of.writelines(diff)
                    print('         ~> comparison successful ! created: ' + \
                            path.basename(htmlFile))
                    updated = True
            elif path.isdir(princiFile):
                fileToDiff = {}
                for fle in listdir(princiFile):
                    if fle.lower().endswith((".f", ".f90")):
                        fileToDiff[fle] = ''
                # Search for orginals
                for mod in cfg['MODULES']:
                    dirpath, _, filenames = next(walk(cfg['MODULES'][mod]['path']))
                    for fle in filenames:
                        # Only looking for fortran files
                        if fle.lower().endswith((".f", ".f90")):
                            if fle in fileToDiff:
                                fileToDiff[fle] = path.join(dirpath, fle)
                print('          +> found:')
                for fle, oriFile in fileToDiff.items():
                    if oriFile != '':
                        print('              - ' + fle)
                        htmlFile = path.join(oneup, fle + '.html')
                        with open(htmlFile, 'w', encoding='utf-8') as of:
                            of.writelines(diffTextFiles(\
                                    oriFile, path.join(princiFile, fle),\
                                    options))
            else:
                raise Exception([{\
                     'name': 'ACTION::diffPRINCI',
                     'msg': 'I could not find your PRINCI file: ' + princiFile}])
        # ~~> associated PRINCI file
        # TODO: case of coupling with multiple PRINCI files
        return updated
###############################################################################
    def compilePRINCI(self, cfg, rebuild):
        """
        Compiles the PRINCI file.
        """
        updated = False
        if not "compile" in self.availacts.split(';'):
            return updated
        xref = self.active["xref"]
        cfgname = self.active['cfg']
        active = self.dids[xref][cfgname]
        try:
            pbin = path.join(cfg['root'], 'builds', cfgname, 'bin')
            plib = cfg['MODULES'][active["code"]]['path'].replace(\
                      path.join(cfg['root'], 'sources'),
                      path.join(cfg['root'], 'builds', cfgname, 'lib'))
            # TODO: Missing pobj argument
            exeFile, updated = \
                processExecutable(active, pbin, plib, cfg['SYSTEM'],\
                                  DICOS[active['dico']]['dico'],\
                                  DICOS[active['dico']]['frgb'],\
                                  cfg['TRACE'], self.bypass)
        except Exception as e:
            raise Exception([filterMessage({\
                    'name': 'ACTION::compilePRINCI'},\
                            e, self.bypass)])  # only one item here
        print('         ~> compilation successful ! created: ' + \
                path.basename(exeFile))
        return updated
###############################################################################
    def runCommand(self, rebuild):
        """
        Direct executions.
        """
        updated = False
        print('     +> executing your command:\n        ' + self.active["do"])
        mes = MESSAGES(size=10)
        # ~~> copy of inputs
        iFile = ''
        exeCmd = self.active["do"]
        if path.isfile(path.join(self.active['path'], self.active["target"])):
            iFile = path.join(self.active['path'], self.active["target"])
            try:
                copyFile(iFile, self.active['safe'])
            except Exception as e:
                raise Exception([filterMessage(\
                    {'name': 'runCommand',
                     'msg': 'I can see your input file ' + iFile + \
                     'but cannot copy it'}, e, True)])
        else:
            # /!\ in that case, you do not copy the target locally
            for elem in sys.path:
                if path.isfile(path.join(elem, self.active["target"])):
                    iFile = path.join(elem, self.active["target"])
            if iFile == '':
                raise Exception([{\
                      'name': 'runCommand',
                      'msg': 'could not find reference to the target: ' + iFile}])
            exeCmd = self.active["do"].replace(self.active["target"], iFile)
        for oFile in self.active["deprefs"]:
            if oFile in self.dids:
                if self.active['cfg'] in self.dids[oFile]:
                    layer = findTargets(self.dids[oFile][self.active['cfg']],
                                        self.active["deprefs"][oFile])
                    if layer != []:
                        if path.isfile(layer[0][0]):
                            try:
                                copyFile(layer[0][0], self.active['safe'])
                            except Exception as e:
                                raise Exception([filterMessage({\
                                     'name': 'runCommand',
                                     'msg': 'I can see your input file ' + layer[0][0]+\
                                     'but cannot copy it'}, e, True)])
                        else:
                            raise Exception([{\
                                    'name': 'runCommand',
                                    'msg': 'could not find reference to the dependant: '+\
                                    layer[0][0]}])
                else:
                    raise Exception([{\
                            'name': 'runCommand',
                            'msg': 'could not find the configuration ' + \
                            self.active['cfg'] + 'for the dependant: ' + oFile}])
            else:
                if self.active["where"] != '':
                    if path.exists(path.join(self.active["where"], oFile)):
                        copyFile(path.join(self.active["where"], oFile),
                                 self.active['safe'])
                elif path.exists(path.join(self.path, oFile)):
                    copyFile(path.join(self.path, oFile), self.active['safe'])
                else:
                    raise Exception([{\
                            'name': 'runCommand',
                            'msg': 'could not find reference to the dependant: ' + \
                            oFile}])
        # ~~> associated secondary inputs
        for xref in self.active["deprefs"]:
            if xref in self.dids.keys():
                cfgname = self.active['cfg']
                if cfgname in self.dids[xref]:
                    active = self.dids[xref][cfgname]
                    if self.active["deprefs"][xref].lower() == "sortie":
                        if path.isfile(active["sortie"]):
                            copyFile(active["sortie"], self.active['safe'])
                        else:
                            raise Exception([{\
                                'name': 'runCommand',
                                'msg': 'could not find reference to the sortie: ' + \
                                active["sortie"]}])
                    elif self.active["deprefs"][xref] in active["outrefs"]:
                        if path.exists(path.join(active['safe'],\
                                    active["outrefs"][self.active["deprefs"][xref]])):
                            try:
                                copyFile(path.join(\
                                        active['safe'],
                                        active["outrefs"][self.active["deprefs"][xref]]),\
                                         self.active['safe'])
                            except Exception as e:
                                raise Exception([filterMessage({\
                                     'name': 'runCommand',
                                     'msg': 'I can see your file ' + \
                                     self.active["deprefs"][xref] + \
                                     'but cannot copy it'}, e, True)])
                        else:
                            raise Exception([{\
                                 'name': 'runCommand',
                                 'msg': 'I cannot see your output file ' + \
                                 self.active["deprefs"][xref]}])
                    else:
                        layer = []
                        for oFile in active["output"]:
                            layer = findTargets(active, self.active["deprefs"][xref])
                            if layer != []:
                                if path.isfile(layer[0][0]):
                                    try:
                                        copyFile(layer[0][0], self.active['safe'])
                                    except Exception as e:
                                        raise Exception([\
                                                filterMessage({\
                                                        'name': 'runCommand',
                                                        'msg': 'I can see your input file ' + \
                                                        layer[0][0] + 'but cannot copy it'},\
                                                e, True)])
                                else:
                                    raise Exception([{\
                                      'name': 'runCommand',
                                      'msg': 'could not find reference to the '\
                                                'dependant: ' + layer[0][0]}])
                        for mod in active["links"]:
                            for iFile in active["links"][mod]["oFS"]:
                                layer = findTargets({
                                    'code': mod,
                                    'output':active["links"][mod]["oFS"]},
                                                    self.active["deprefs"][xref])
                                if layer != []:
                                    if path.isfile(layer[0][0]):
                                        try:
                                            copyFile(layer[0][0], self.active['safe'])
                                        except Exception as e:
                                            raise Exception([filterMessage({\
                                                    'name': 'runCommand',\
                                                    'msg': 'I can see your input file ' +\
                                                    layer[0][0] + 'but cannot copy it'},\
                                                            e, True)])
                                    else:
                                        raise Exception([{\
                                             'name': 'runCommand',
                                             'msg': 'could not find reference to the '\
                                             'dependant: ' + layer[0][0]}])
                        if layer == []:
                            raise Exception([{\
                                    'name': 'runCommand',\
                                    'msg': 'could not find reference to the linked file: ' +\
                                    self.active["deprefs"][xref]}])
        # ~~> execute command locally
        chdir(self.active['safe'])
        try:
            tail, code = mes.runCmd(exeCmd, self.bypass)
            updated = True
        except Exception as e:
            raise Exception([filterMessage({\
                    'name': 'runCommand',\
                    'msg': 'something went wrong when executing you command.'},\
                             e, True)])
        if code != 0:
            raise Exception([{\
                 'name': 'runCommand',
                 'msg': 'Could not run your command (' + exeCmd + \
                 ').\n        ' + tail}])
        # ~~> copy of outputs /!\ you are replacing one config by another ... do
        # the same as for runCAS
        for oFile in self.active["outrefs"]:
            if path.exists(path.join(self.active['safe'],
                                     self.active["outrefs"][oFile])):
                try:
                    copyFile(path.join(self.active['safe'],\
                                       self.active["outrefs"][oFile]),\
                             self.active['path'])
                except Exception as e:
                    raise Exception([filterMessage({\
                            'name': 'runCommand',\
                            'msg': 'I can see your file ' + oFile + ': ' +\
                            self.active["outrefs"][oFile] +\
                            'but cannot copy it'},\
                                    e, True)])
            else:
                raise Exception([{\
                        'name': 'runCommand',\
                        'msg': 'I cannot see your output file ' + oFile +\
                        ': ' + self.active["outrefs"][oFile]}])
        return updated
