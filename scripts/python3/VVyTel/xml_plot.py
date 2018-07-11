# -*- coding: utf-8 -*-
"""
Created on Thu Jun 14 12:03:22 2018

@author: dalledonne
"""
from os import path
from utils.messages import filterMessage
from VVyTel.telemac_xml_tools import findTargets
from postel.mtlplots.figure_1d import Figure1D
from postel.mtlplots.figure_2d import Figure2D
from postel.mtlplots.myplot2d import DECO_DEFAULT as decoDefault2D
try:
    from mayavi import mlab
    MAYAVI_AVAIL = True
except ImportError:
    MAYAVI_AVAIL = False
if MAYAVI_AVAIL:
    from postel.mtlplots.myplot3d import DECO_DEFAULT as decoDefault3D
    from postel.mtlplots.figure_3d import Figure3D

    # _____________________________________________________//        \\
    # ______________________________________________________>> PLOT <<
    #                                                      \\        //
    # for ploting in xmlRoot.findall(typePlot):
#if xmlChild.tag[0:4] == "plot" and not runOnly:
def xml_plot(bypass, cast, caster, dc, do, plot, rank, rankdo, reports, save,\
             xcpt, xmlChild, xmlConfig, xmlFile):
    report = {'type': 'plot'}
    report.update(dc.filtrkeys)
    updated = False
    # /!\ typePlot should be in ['plot1d','plot2d','plot3d','plotpv']
    typePlot = xmlChild.tag
    # TODO: This will eventually be removed
    if "type" not in xmlChild.attrib:
        if len(typePlot) == 4:
            raise Exception([{\
                'name': 'runXML',
                'msg': 'do not know what dimension your plotted data will '\
                          'be in: ' + xmlChild.attrib["xref"]}])
        elif len(typePlot) == 6:  # defaults for each type
            if typePlot[4:6] == '1d':
                xmlChild.set("type", typePlot[4:6] + ':history')
            if typePlot[4:6] == '2d':
                xmlChild.set("type", typePlot[4:6] + ':p-section')
            if typePlot[4:6] == '3d':
                xmlChild.set("type", typePlot[4:6] + ':i-surface')
        else:
            raise Exception([{\
                'name': 'runXML',
                'msg': 'the type of your plot should be in: '\
                         '["plot1d","plot2d","plot3d","plotpv"] for ' + \
                          xmlChild.attrib["xref"]}])
    else:
        if len(typePlot) == 4:
            if len(xmlChild.attrib["type"].split(':')) == 2:
                typePlot = typePlot + xmlChild.attrib["type"].split(':')[0]
            else:
                raise Exception([{\
                    'name': 'runXML',
                    'msg': 'do not know what dimension your plotted data '\
                             'will be in: ' + xmlChild.attrib["xref"]}])
        elif len(typePlot) == 6:
            if len(xmlChild.attrib["type"].split(':')) == 2:
                if typePlot[4:6] != xmlChild.attrib["type"].split(':')[0]:
                    raise Exception([{\
                        'name': 'runXML',
                        'msg': 'inconsistency in the dimension of your plotted'\
                                  'data in: ' + xmlChild.attrib["xref"]}])
            else:
                xmlChild.attrib["type"] = typePlot[4:6] + ":" + \
                                                  xmlChild.attrib["type"]
        else:
            raise Exception([{\
              'name': 'runXML',
              'msg': 'the type of your plot should be in: '\
                        '["plot1d","plot2d","plot3d","plotpv"] for ' + \
                        xmlChild.attrib["xref"]}])
    plot.active['type'] = typePlot
    ploting = xmlChild
    # ~~ Step 1. Common check for keys ~~~~~~~~~~~~~~~~~~~~~~~~
    try:
        plot.addDraw(ploting, rank)
        report.update({'type': 'plot',
                       'xref': plot.active['xref'],
                       'updt': False,
                       'fail': False,
                       'warn': False,
                       'rank': plot.active['rank'],
                       'value': 0,
                       'title': 'This was ignored'})
    except Exception as e:
        xcpt.append(filterMessage({\
            'name': 'runXML',
            'msg': 'add plot to the list'}, e, bypass))
#        continue  # bypass the rest of the for loop
        return
    # ~~> Temper with rank but still gather intelligence
    rankdo = plot.dids[typePlot][plot.active['xref']]['rank']
    # ~~ Step 2. Cumul layers ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for layer in ploting.findall("layer"):
        try:
            index, namex = plot.addSubTask(layer)
            target = plot.tasks[namex][index]["target"]
        except Exception as e:
            xcpt.append(filterMessage({\
                 'name': 'runXML',
                 'msg': 'add layer to the list'}, e, bypass))
            continue  # bypass the rest of the for loop
        # ~~> round up targets and their configurations looking in exes and
        # does
        xref = target
        src = ''
        if len(target.split(':')) > 1:
            xref, src = target.split(':')
        if xref in cast.dids['cast']:
            if src == '':
                src = plot.tasks[namex][index]['vars'].split(';')[0]\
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
                     'name': 'runXML',
                     'msg': 'could not find reference to draw the cast: ' + \
                              xref + ':' + src}])
            else:
                plot.targetSubTask(layers, index, namex)
        elif src != '':
            if xref in save.dids:
                layers = {}
                oneFound = False
                for cfgname in xmlConfig:
                    oneFound = True
                    if cfgname not in save.dids[xref]:
                        continue
                    findlayer = findTargets(save.dids[xref][cfgname], src)
                    if findlayer != []:
                        layers.update({cfgname: findlayer})
                if oneFound and layers == {}:
                    raise Exception([{\
                      'name': 'runXML',
                      'msg': 'could not find reference to draw the extract: '\
                                + xref + ':' + src}])
                else:
                    plot.targetSubTask(layers, index, namex)
            elif xref in do.dids:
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
                    xcpt.append({\
                         'name': 'runXML',
                         'msg': 'could not find reference to draw the action: '\
                                  + xref + ':' + src})
                    plot.targetSubTask({}, index, namex)
                    continue  # bypass the rest of the for loop
                else:
                    plot.targetSubTask(layers, index, namex)
            else:
                raise Exception([{\
                  'name': 'runXML',
                  'msg': 'could not find reference to draw the action: ' \
                            + xref}])
        else:
            if plot.tasks[namex][index]["where"] != '':
                if path.exists(path.join(\
                        plot.tasks[namex][index]["where"], target)):
                    findlayer = {}
                    t = path.splitext(path.basename(target))[1].lower()[1:]
                    for cfgname in xmlConfig:
                        findlayer.update({cfgname:[[path.join(\
                                plot.tasks[namex][index]["where"],\
                                target)], '', t]})
                    plot.targetSubTask(findlayer, index, namex)
                else:
                    raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'could not find reference to extract the action: '\
                            + target + ' where ' +\
                            plot.tasks[namex][index]["where"]}])
            elif path.exists(path.join(plot.path, target)):
                findlayer = {}
                t = path.splitext(path.basename(target))[1].lower()[1:]
                for cfgname in xmlConfig:
                    findlayer.update({cfgname:\
                        [[path.join(plot.path, target)], '', t]})
                plot.targetSubTask(findlayer, index, namex)
            else:
                raise Exception([{\
                        'name': 'runXML',\
                        'msg': 'could not find reference to extract the action: '+\
                        target}])
        # ~~> round up decos, replacing the name by the associated deco dico
        # > at the action level
        if type(plot.tasks['deco']) == type(''):
            if plot.tasks['deco'] != '':
                decos = plot.tasks['deco'].split(';')
                plot.tasks['deco'] = {}
                for deco in decos:
                    if deco in dc.dids['deco']:
                        plot.tasks['deco'].update(dc.dids['deco'][deco])
                    else:
                        raise Exception([{\
                          'name': 'runXML',
                          'msg': 'could not find reference to deco tag <' + \
                                    deco + '> for figure "' + plot.tasks['xref'] +\
                                    '"'}])
            elif plot.tasks['xref'] in dc.dids['deco']:
                plot.tasks['deco'] = dc.dids['deco'][plot.tasks['xref']]
            else:
                if typePlot[4:6] == '1d':
                    plot.tasks['deco'] = {}  # {'look':[decoDefault1D]}
                if typePlot[4:6] == '2d':
                    plot.tasks['deco'] = decoDefault2D
                if typePlot[4:6] == '3d':
                    if not MAYAVI_AVAIL:
                        return
                    plot.tasks['deco'] = decoDefault3D
        # > at the layer level
        if type(plot.tasks[namex][index]['deco']) == type(''):
            if plot.tasks[namex][index]['deco'] != '':
                decos = plot.tasks[namex][index]['deco'].split(';')
                plot.tasks[namex][index]['deco'] = {}
                for deco in decos:
                    if deco in dc.dids['deco']:
                        for name in dc.dids['deco'][deco]:
                            if name in ['look', 'data']:
                                plot.tasks[namex][index]['deco']\
                                     .update(dc.dids['deco'][deco][name][0])
                    else:
                        raise Exception([{\
                          'name': 'runXML',
                          'msg': 'could not find reference to layer deco tag: '\
                                    + deco + ' for figure ' + plot.tasks['xref']}])
            else:
                if typePlot[4:6] == '1d':
                    # {'look':[decoDefault1D]}
                    plot.tasks[namex][index]['deco'] = {}
                if typePlot[4:6] == '2d':
                    plot.tasks[namex][index]['deco'] = decoDefault2D
                if typePlot[4:6] == '3d':
                    if not MAYAVI_AVAIL:
                        return
                    plot.tasks[namex][index]['deco'] = decoDefault3D
    plot.update(plot.tasks)
    if xcpt != []:
        raise Exception({\
            'name': 'runXML',
            'msg': 'looking at targets in xmlFile: ' + xmlFile,
            'tree': xcpt})
    # ~~ Matrix distribution by plot types ~~~~~~~~~~~~~~~~~~~~~~~~~~
    # /!\ configurations cannot be called "together" or
    # "distinct" or "oneofall"
    # for xref in plot.order:
    #    for did in plot.dids:
    #        if xref in plot.dids[did]: typePlot = did
    xref = plot.tasks['xref']
    draw = plot.dids[typePlot][xref]
    if not "layers" in draw:
#        continue
        return
    oneFound = False
    for layer in draw["layers"]:
        if layer['fileName'] != {}:
            oneFound = True
    if not oneFound:
#        continue
        return
    print('     +> reference: ' + xref + ' of type ' + typePlot)
    # now done with strings as arrays proved to be too challenging
    xlayers = ''
    for layer in draw["layers"]:
        if layer['config'] == 'together':
            xys = []
            for x in xlayers.split('|'):
                xys.append((x + ';' + ':'.join(layer['fileName'].keys()))\
                    .strip(';'))
            xlayers = '|'.join(xys)
        elif layer['config'] == 'distinct':
            xys = []
            for key in layer['fileName']:
                for x in xlayers.split('|'):
                    xys.append((x + ';' + key).strip(';'))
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
    if xlayers == '':
        # xcpt.append({\
        #     'name':'runXML',
        #     'msg':'could not find reference to draw the action: '+target})
#        continue
        return
    nbFile = 0
    alayers = xlayers.split('|')
    for cfglist in alayers:
        # ~~> Figure name
        if len(alayers) == 1:
            figureName = '.'.join([xref.replace(' ', '_'), draw['saveas']])
        else:
            nbFile += 1
            figureName = '.'.join(\
                    [xref.replace(' ', '_'), str(nbFile), draw['saveas']])
        print('         ~> saved as: ' + figureName)
        figureName = path.join(path.dirname(xmlFile), figureName)
        # ~~> Create Figure
        if typePlot[4:6] == "1d":
            figure = Figure1D(caster, draw)
        elif typePlot[4:6] == "2d":
            figure = Figure2D(caster, draw)
        elif typePlot[4:6] == "3d":
            if not MAYAVI_AVAIL:
                return
            figure = Figure3D(caster, draw)
        display = False
        for layer, cfgs in zip(draw["layers"], cfglist.split(';')):
            for cfg in cfgs.split(':'):
                display = display or xmlConfig[cfg]['options'].display
                for fle in layer['fileName'][cfg][0]:
                    figure.add(layer['fileName'][cfg][2],\
                               {'file': fle,
                                'deco': layer["deco"],
                                'xref': xref,
                                'vars': layer["vars"],
                                'extract': layer["extract"],
                                'sample': layer["sample"],
                                'type': layer['type'],
                                'time': layer["time"]})
        if display:
            figure.show()
        else:
            figure.save(figureName)
        updated = True
    if updated:
        report.update({'updt': updated, 'title': 'My work is done'})
    if xcpt != []:
        raise Exception({\
            'name': 'runXML',
            'msg': 'looking at plotting in xmlFile: ' + xmlFile,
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
