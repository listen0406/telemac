# -*- coding: utf-8 -*-
"""
Created on Thu Jun 14 11:09:11 2018

@author: dalledonne
"""
from os import path
from utils.messages import filterMessage
from VVyTel.telemac_xml_tools import findTargets
from postel.mtlplots.myplot1d import DECO_DEFAULT as decoDefault1D
from postel.mtlplots.myplot2d import DECO_DEFAULT as decoDefault2D
try:
    from mayavi import mlab
    MAYAVI_AVAIL = True
except ImportError:
    MAYAVI_AVAIL = False
if MAYAVI_AVAIL:
    from postel.mtlplots.myplot3d import DECO_DEFAULT as decoDefault3D
from postel.mtlplots.dumper_1d import Dumper1D
from postel.mtlplots.dumper_2d import Dumper2D
from postel.mtlplots.dumper_3d import Dumper3D
    # _____________________________________________________//        \\
    # ______________________________________________________>> SAVE <<
    #                                                      \\        //
    # did has all the IO references and the latest sortie files
    # for extracting in xmlRoot.findall(typeSave):
#if xmlChild.tag[0:4] == "save" and not runOnly:
def xml_save(bypass, cast, caster, dc, do, rank, reports, save, typePlot, xcpt,\
             xmlChild, xmlConfig, xmlFile):
    report = {'type': 'save'}
    report.update(dc.filtrkeys)
    updated = False
    # /!\ typeSave should be in ['save1d','save2d','save3d']
    typeSave = xmlChild.tag
    # TODO: This will eventually be removed
    if "type" not in xmlChild.attrib:
        if len(typeSave) == 4:
            raise Exception([{\
                'name': 'runXML',
                'msg': 'do not know what dimension your saved data will '\
                         'be in: ' + xmlChild.attrib["xref"]}])
        elif len(typeSave) == 6:  # defaults for each type
            if typePlot[4:6] == '1d':
                xmlChild.set("type", typePlot[4:6] + ':history')
            if typePlot[4:6] == '2d':
                xmlChild.set("type", typePlot[4:6] + ':p-section')
            if typePlot[4:6] == '3d':
                xmlChild.set("type", typePlot[4:6] + ':i-surface')
        else:
            raise Exception([{\
                'name': 'runXML',
                'msg': 'the type of your saved data should be in: '\
                         '["save1d","save2d","save3d"] for ' + \
                         xmlChild.attrib["xref"]}])
    else:
        if len(typeSave) == 4:
            if len(xmlChild.attrib["type"].split(':')) == 2:
                typeSave = typeSave + xmlChild.attrib["type"].split(':')[0]
            else:
                raise Exception([{\
                    'name': 'runXML',
                    'msg': 'do not know what dimension your saved data will '\
                             'be in: ' + xmlChild.attrib["xref"]}])
        elif len(typeSave) == 6:
            if len(xmlChild.attrib["type"].split(':')) == 2:
                if typeSave[4:6] != xmlChild.attrib["type"].split(':')[0]:
                    raise Exception([{\
                        'name': 'runXML',
                        'msg': 'inconsistency in the dimension of your plotted'\
                                 ' data in: ' + xmlChild.attrib["xref"]}])
            else:
                xmlChild.attrib["type"] = typeSave[4:6] + ":" + \
                                                  xmlChild.attrib["type"]
        else:
            raise Exception([{\
                    'name': 'runXML',
                    'msg': 'the type of your saved data should be in: '\
                    '["save1d","save2d","save3d"] for ' +\
                    xmlChild.attrib["xref"]}])
    save.active['type'] = typeSave
    extracting = xmlChild
    # ~~ Step 1. Common check for keys ~~~~~~~~~~~~~~~~~~~~~~~~
    try:
        save.addGroup(extracting, rank)
        report.update({'xref': save.active['xref'],
                       'updt': False,
                       'fail': False,
                       'warn': False,
                       'rank': save.active['rank'],
                       'value': 0,
                       'title': 'This was ignored'})
    except Exception as e:
        xcpt.append(filterMessage({\
                'name': 'runXML',\
                'msg': 'add extract object to the list'}, e, bypass))
#        continue  # bypass the rest of the for loop
        return
    # ~~> Temper with rank but still gather intelligence
    rankdo = save.dids[typeSave][save.active['xref']]['rank']
    # ~~> Default output formats
    if save.dids[typeSave][save.active['xref']]['saveas'] == '':
        if typeSave[4:6] == "1d":
            save.dids[typeSave][save.active['xref']]['saveas'] = 'csv'
        if typeSave[4:6] == "2d":
            save.dids[typeSave][save.active['xref']]['saveas'] = 'slf'
        if typeSave[4:6] == "3d":
            save.dids[typeSave][save.active['xref']]['saveas'] = 'slf'
    # ~~ Step 2. Cumul layers ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for layer in extracting.findall("layer"):
        try:
            index, namex = save.addSubTask(layer)
            target = save.tasks[namex][index]["target"]
        except Exception as e:
            xcpt.append(filterMessage({\
                    'name': 'runXML',\
                    'msg': 'add layer to the list'}, e, bypass))
#            continue  # bypass the rest of the for loop
            return
        # ~~> round up targets and their configurations looking in exes and
        # does
        xref = target
        src = ''
        if len(target.split(':')) > 1:
            xref, src = target.split(':')
        if xref in cast.dids['cast']:
            if src == '':
                src = save.tasks[namex][index]['vars'].split(';')[0]\
                                                                  .split(':')[0]
            layers = {}
            oneFound = False
            findlayer = []
            for cfgname in xmlConfig:
                for var in cast.dids['cast'][xref]['vars']:
                    if src == var['xref']:
                        oneFound = True
                        findlayer = [[src], '', '']
                if findlayer != []:
                    layers.update({cfgname: findlayer})
            if layers == {}:
                raise Exception([{\
                        'name': 'runXML',\
                        'msg': 'could not find reference to save the cast: ' + \
                        xref + ':' + src}])
            else:
                save.targetSubTask(layers, index, namex)
        elif src != '':
            if xref in do.dids:
                layers = {}
                oneFound = False
                for cfgname in xmlConfig:
                    oneFound = True
                    if cfgname not in do.dids[xref]:
                        continue
                    findlayer = findTargets(do.dids[xref][cfgname], src)
                    if findlayer != []:
                        layers.update({cfgname: findlayer})
                if oneFound and layers == {}:
                    raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'could not find reference to extract within '\
                            'actions: ' + xref + ':' + src}])
                else:
                    save.targetSubTask(layers, index, namex)
            else:
                raise Exception([{\
                        'name': 'runXML',\
                        'msg': 'could not find reference to extract the action: '\
                        + xref + ':' + src}])
        else:
            if save.tasks[namex][index]["where"] != '':
                if path.exists(path.join(\
                        save.tasks[namex][index]["where"], target)):
                    findlayer = {}
                    t = path.splitext(path.basename(target))[1].lower()[1:]
                    for cfgname in xmlConfig:
                        findlayer.update({cfgname:[[path.join(\
                                save.tasks[namex][index]["where"],\
                                target)], '', t]})
                    save.targetSubTask(findlayer, index, namex)
                else:
                    raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'could not find reference to extract the '\
                            'action: ' + target + ' where ' +\
                            save.tasks[namex][index]["where"]}])
            elif path.exists(path.join(save.path, target)):
                findlayer = {}
                t = path.splitext(path.basename(target))[1].lower()[1:]
                for cfgname in xmlConfig:
                    findlayer.update({cfgname: [[\
                              path.join(save.path, target)], '', t]})
                save.targetSubTask(findlayer, index, namex)
            else:
                raise Exception([{\
                    'name': 'runXML',
                    'msg': 'could not find reference to extract the action: '\
                             + target}])
        # ~~> round up decos, replacing the name by the associated deco dico
        # > at the action level
        if type(save.tasks['deco']) == type(''):
            if save.tasks['deco'] != '':
                decos = save.tasks['deco'].split(';')
                save.tasks['deco'] = {}
                for deco in decos:
                    if deco in dc.dids['deco']:
                        save.tasks['deco'].update(dc.dids['deco'][deco])
                    else:
                        raise Exception([{\
                                'name': 'runXML',\
                                'msg': 'could not find reference to deco tag <' + \
                                deco + '> for figure "' +\
                                save.tasks['xref'] + '"'}])
            elif save.tasks['xref'] in dc.dids['deco']:
                save.tasks['deco'] = dc.dids['deco'][save.tasks['xref']]
            else:
                if typeSave[4:6] == '1d':
                    save.tasks['deco'] = decoDefault1D
                if typeSave[4:6] == '2d':
                    save.tasks['deco'] = decoDefault2D
                if typeSave[4:6] == '3d':
                    if not MAYAVI_AVAIL:
                        return
                    save.tasks['deco'] = decoDefault3D
        # > at the layer level
        if type(save.tasks[namex][index]['deco']) == type(''):
            if save.tasks[namex][index]['deco'] != '':
                decos = save.tasks[namex][index]['deco'].split(';')
                save.tasks[namex][index]['deco'] = {}
                for deco in decos:
                    if deco in dc.dids['deco']:
                        for name in dc.dids['deco'][deco]:
                            if name in ['look', 'data']:
                                save.tasks[namex][index]['deco']\
                                     .update(dc.dids['deco'][deco][name][0])
                    else:
                        raise Exception([{\
                                'name': 'runXML',\
                                'msg': 'could not find reference to deco tag <' + \
                                deco + '> for figure "' +\
                                save.tasks['xref'] + '"'}])
            else:
                if typeSave[4:6] == '1d':
                    save.tasks[namex][index]['deco'] = decoDefault1D
                if typeSave[4:6] == '2d':
                    save.tasks[namex][index]['deco'] = decoDefault2D
                if typeSave[4:6] == '3d':
                    save.tasks[namex][index]['deco'] = decoDefault3D
    save.update(save.tasks)
    if xcpt != []:
        raise Exception({\
            'name': 'runXML',
            'msg': 'looking at extractions in xmlFile: ' + xmlFile,
            'tree': xcpt})
    # ~~ Matrix distribution by extraction types ~~~~~~~~~~~~~~~~~~~~
    # for xref in save.order:
    #    for did in save.dids:
    #        if xref in save.dids[did]: typeSave = did
    xref = save.tasks['xref']
    task = save.dids[typeSave][xref]
    if not "layers" in task:
#        continue
        return
    oneFound = False
    for layer in task["layers"]:
        if layer['fileName'] != {}:
            oneFound = True
    if not oneFound:
#        continue
        return
    print('     +> reference: ' + xref + ' of type ' + typeSave)
    # now done with strings as arrays proved to be too challenging
    xlayers = ''
    for layer in task["layers"]:
        if layer['config'] == 'together':
            xys = []
            for x in xlayers.split('|'):
                xys.append((x + ';' + ':'.join(layer['fileName'].keys()))\
                    .strip(';'))
            xlayers = '|'.join(xys)
        elif layer['config'] == 'distinct':
            ylayers = layer['fileName'].keys()
            xys = []
            for i in range(len(ylayers)):
                for x in xlayers.split('|'):
                    xys.append((x + ';' + ylayers[i]).strip(';'))
            xlayers = '|'.join(xys)
        elif layer['config'] == 'oneofall':
            xys = []
            # /!\ you are sure to have at least one (?)
            cfg = list(layer['fileName'])[0]
            for x in xlayers.split('|'):
                xys.append((x + ';' + cfg).strip(';'))
            xlayers = '|'.join(xys)
        else:
            if layer['config'] in layer['fileName']:
                xys = []
                for x in xlayers.split('|'):
                    xys.append((x + ';' + layer['config']).strip(';'))
            xlayers = '|'.join(xys)
    nbFile = 0
    alayers = xlayers.split('|')
    for cfglist in alayers:
        # ~~> Figure name
        if len(alayers) == 1:
            extractName = '.'.join([xref.replace(' ', '_'), task['saveas']])
        else:
            nbFile += 1
            extractName = '.'.join(\
                    [xref.replace(' ', '_'), str(nbFile), task['saveas']])
        print('         ~> saved as: ' + extractName)
        extractName = path.join(path.dirname(xmlFile), extractName)
        # ~~> Create Figure
        if typeSave[4:6] == "1d":
            figure = Dumper1D(caster, task)
        if typeSave[4:6] == "2d":
            figure = Dumper2D(caster, task)
        if typeSave[4:6] == "3d":
            if not MAYAVI_AVAIL:
                return
            figure = Dumper3D(caster, task)
        for layer, cfgs in zip(task["layers"], cfglist.split(';')):
            for cfg in cfgs.split(':'):
                for fle in layer['fileName'][cfg][0]:
                    figure.add(layer['fileName'][cfg][2],\
                               {'file': fle,
                                'deco': {},
                                'xref': xref,
                                'vars': layer["vars"],
                                'extract': layer["extract"],
                                'sample': layer["sample"],
                                'type': task['type'],
                                'time': layer["time"]})
        figure.save(extractName)
        updated = True
    if updated:
        report.update({'updt': updated, 'title': 'My work is done'})
    if xcpt != []:
        raise Exception({\
            'name': 'runXML',
            'msg': 'looking at savings in xmlFile: ' + xmlFile,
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
