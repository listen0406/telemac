r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# _____                                    __________________________________
# ____/ Specific TELEMAC Toolbox /_________________________________/
#
# _____                             _______________________________________
# ____/ General XML Toolbox /______________________________________/
#
#    Global dictionnaries to avoid having to read these more than once
#    The keys are the full path to the dictionnaries and therefore
#        allows for <root> and <version> to change
from os import path, mkdir, listdir
from utils.files import copyFile, putFileContent
from execution.parserKeywords import scanDICO, scanCAS, readCAS, rewriteCAS, \
                                     getIOFilesSubmit
from postel.parser_output import get_latest_output_files

###############################################################################
def getDICO(cfg, code, DICOS):
    dicoFile = path.join(cfg['MODULES'][code]['path'], code + '.dico')
    if dicoFile not in DICOS:
        frgb, dico = scanDICO(dicoFile)
        idico, odico = getIOFilesSubmit(frgb, dico)
        DICOS.update({dicoFile:{\
                'frgb': frgb,
                'dico': dico,
                'input': idico,
                'output': odico}})
    return dicoFile
###############################################################################
def getXMLKeys(xml, do):
    """
        Will read the xml's XML keys based on the template do.
        +: those with None are must have
        +: those without None are optional and reset if there
        Will add extra keys even if it does ont know what to do.
    """
    xcpt = []  # try all keys for full report
    done = do.copy()  # shallow copy is here sufficient
    for key in done:
        if key not in xml.keys():
            if done[key] is None:
                xcpt.append({'name': 'getXMLKeys',
                             'msg': 'cannot find the key: ' + key})
        else:
            done[key] = xml.attrib[key]
    if xcpt != []:
        raise Exception(xcpt)  # raise full report
    for key in xml.keys():
        if key not in done:
            done[key] = xml.attrib[key]
    return done
###############################################################################
def setSafe(casFile, cas, idico, odico, safe):
    sacFile = path.join(safe, path.basename(casFile))
    putFileContent(sacFile, rewriteCAS(cas))
    # copyFile(casFile,safe)    # TODO: look at relative paths
    wDir = path.dirname(casFile)
    # ~~> process sortie files if any
    sortieFiles = get_latest_output_files(sacFile)
    # ~~> process input / output
    iFS = []
    oFS = []
    for k, v in zip(*cas[1]):
        if k in idico:
            val = v[0].strip("'\"")
            if idico[k].split(';')[-1] == 'CAS':
                continue
            if val == '':
                continue
            if path.isdir(path.join(wDir, val)):
                if not path.exists(path.join(safe, val)):
                    mkdir(path.join(safe, val))
                for fle in listdir(path.join(wDir, val)):
                    if fle == val:
                        continue
                    copyFile(path.join(wDir, val, fle), path.join(safe, val))
            else:
                copyFile(path.join(wDir, val), safe)
            ifile = path.join(safe, val)
            iFS.append([k, [ifile], idico[k]])
        if k in odico:
            val = v[0].strip("'\"")
            ofile = path.join(safe, val)
            oFS.append([k, [ofile], odico[k]])
    return sortieFiles, iFS, oFS
###############################################################################
def findTargets(dido, src):
    layer = []

    if src in dido:
        if src == 'outrefs':
            layer = [[], '', src]
            for k in dido[src]:
                layer[0].append(path.join(dido['path'], k, dido[src][k]))
        else:
            layer = [dido[src], '', src]
    if layer == [] and 'input' in dido:
        for _, j, k in dido['input']:
            k = k.split(';')
            if src in k[1]:  # filename, fileForm, fileType
                # /!\ Temporary fix because TOMAWAC's IOs names are not yet
                # standard TELEMAC
                if k[5] == 'SCAL':
                    k[5] = k[1]
                # \!/
                layer = [j, k[3], k[5]]
    if layer == [] and 'output' in dido:
        if dido['code'] == 'postel3d':
            for fle in dido['output']:
                #if src == path.basename(file):
                if src == path.basename(fle):
                    layer = [[fle], '', 'SELAFIN']
        else:
            for _, j, k in dido['output']:
                k = k.split(';')
                if src in k[1]:  # filename, fileForm, fileType
                    # /!\ Temporary fix because TOMAWAC's IOs names are not yet
                    # standard TELEMAC
                    if k[5] == 'SCAL':
                        k[5] = k[1]
                    # \!/
                    layer = [j, k[3], k[5]]
    if layer == [] and 'links' in dido:
        for mod in dido['links']:
            if layer == [] and 'iFS' in dido['links'][mod]:
                for _, j, k in dido['links'][mod]['iFS']:
                    k = k.split(';')
                    if src in k[1]:  # filename, fileForm, fileType
                        # /!\ Temporary fix because TOMAWAC's IOs names are not yet
                        # standard TELEMAC
                        if k[5] == 'SCAL':
                            k[5] = k[1]
                        # \!/
                        layer = [j, k[3], k[5]]
            if layer == [] and 'oFS' in dido['links'][mod]:
                if dido['links'][mod]['code'] == 'postel3d':
                    for fle in dido['links'][mod]['oFS']:
                        if src == path.basename(fle):
                            layer = [[fle], '', 'SELAFIN']
                else:
                    for _, j, k in dido['links'][mod]['oFS']:
                        k = k.split(';')
                        if src in k[1]:  # filename, fileForm, fileType
                            # /!\ Temporary fix because TOMAWAC's IOs names are not
                            # yet standard TELEMAC
                            if k[5] == 'SCAL':
                                k[5] = k[1]
                            # \!/
                            layer = [j, k[3], k[5]]

    if layer == [] and 'type' in dido:
        if dido['type'] == src:
            layer = [[dido['target']], '', src]
    return layer
