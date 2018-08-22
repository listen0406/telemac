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
from utils.files import copy_file, put_file_content
from execution.parser_keywords import scan_dico, rewrite_cas, \
                                      get_io_files_submit
from postel.parser_output import get_latest_output_files

###############################################################################
def get_dico(cfg, code, dicos):
    dico_file = path.join(cfg['MODULES'][code]['path'], code + '.dico')
    if dico_file not in dicos:
        frgb, dico = scan_dico(dico_file)
        idico, odico = get_io_files_submit(frgb, dico)
        dicos.update({dico_file:{\
                'frgb': frgb,
                'dico': dico,
                'input': idico,
                'output': odico}})
    return dico_file
###############################################################################
def get_xml_keys(xml, todo):
    """
        Will read the xml's XML keys based on the template todo.
        +: those with None are must have
        +: those without None are optional and reset if there
        Will add extra keys even if it does ont know what to todo.
    """
    xcpt = []  # try all keys for full report
    done = todo.copy()  # shallow copy is here sufficient
    for key in done:
        if key not in xml.keys():
            if done[key] is None:
                xcpt.append({'name': 'get_xml_keys',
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
def set_safe(cas_file, cas, idico, odico, safe):
    sac_file = path.join(safe, path.basename(cas_file))
    put_file_content(sac_file, rewrite_cas(cas))
    w_dir = path.dirname(cas_file)
    # ~~> process sortie files if any
    sortie_files = get_latest_output_files(sac_file)
    # ~~> process input / output
    in_files = []
    out_files = []
    for k, v in zip(*cas[1]):
        if k in idico:
            val = v[0].strip("'\"")
            if idico[k].split(';')[-1] == 'CAS':
                continue
            if val == '':
                continue
            if path.isdir(path.join(w_dir, val)):
                if not path.exists(path.join(safe, val)):
                    mkdir(path.join(safe, val))
                for fle in listdir(path.join(w_dir, val)):
                    if fle == val:
                        continue
                    copy_file(path.join(w_dir, val, fle), path.join(safe, val))
            else:
                copy_file(path.join(w_dir, val), safe)
            ifile = path.join(safe, val)
            in_files.append([k, [ifile], idico[k]])
        if k in odico:
            val = v[0].strip("'\"")
            ofile = path.join(safe, val)
            out_files.append([k, [ofile], odico[k]])
    return sortie_files, in_files, out_files
###############################################################################
def find_targets(dido, src):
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
            if src in k[1]:  # filename, filefrom, filetype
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
                if src in k[1]:  # filename, filefrom, filetype
                    # /!\ Temporary fix because TOMAWAC's IOs names are not yet
                    # standard TELEMAC
                    if k[5] == 'SCAL':
                        k[5] = k[1]
                    # \!/
                    layer = [j, k[3], k[5]]
    if layer == [] and 'links' in dido:
        for mod in dido['links']:
            if layer == [] and 'in_files' in dido['links'][mod]:
                for _, j, k in dido['links'][mod]['in_files']:
                    k = k.split(';')
                    if src in k[1]:  # filename, filefrom, filetype
                        # /!\ Temporary fix because TOMAWAC's IOs names are not
                        # yet standard TELEMAC
                        if k[5] == 'SCAL':
                            k[5] = k[1]
                        # \!/
                        layer = [j, k[3], k[5]]
            if layer == [] and 'out_files' in dido['links'][mod]:
                if dido['links'][mod]['code'] == 'postel3d':
                    for fle in dido['links'][mod]['out_files']:
                        if src == path.basename(fle):
                            layer = [[fle], '', 'SELAFIN']
                else:
                    for _, j, k in dido['links'][mod]['out_files']:
                        k = k.split(';')
                        if src in k[1]:  # filename, filefrom, filetype
                            # /!\ Temporary fix because TOMAWAC's IOs names are
                            # not yet standard TELEMAC
                            if k[5] == 'SCAL':
                                k[5] = k[1]
                            # \!/
                            layer = [j, k[3], k[5]]

    if layer == [] and 'type' in dido:
        if dido['type'] == src:
            layer = [[dido['target']], '', src]
    return layer
