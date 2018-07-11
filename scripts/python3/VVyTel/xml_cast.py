# -*- coding: utf-8 -*-
"""
Created on Thu Jun 14 09:38:59 2018

@author: dalledonne
"""
from os import path
try:
    # Available in python 3.5
    from math import gcd
except ImportError:
    from fractions import gcd
from argparse import Namespace
from utils.messages import filterMessage
from VVyTel.telemac_xml_tools import findTargets
from VVyTel.math_xml_tools import mapdiff, checkval
import numpy as np
import math
from os import mkdir
    # _____________________________________________________//        \\
    # ______________________________________________________>> CAST <<
    #                                                      \\        //
#if xmlChild.tag[0:4] == "cast" and not runOnly:
def xml_cast(DICOS, bypass, cast, caster, dc, do, rank, rankdo, rankdont,\
             reports, save, space, xcpt, xmlChild, xmlConfig, xmlFile):
    report = {'type': 'cast'}
    report.update(dc.filtrkeys)
    typeCast = xmlChild.tag
    cast.active['type'] = typeCast
    casting = xmlChild
    # ~~ Step 1. Common check for keys ~~~~~~~~~~~~~~~~~~~~~~~~
    try:
        cast.addCast(casting, rank)
        report.update({\
                'xref': cast.tasks['xref'],
                'updt': False,
                'rank': cast.tasks['rank']})
    except Exception as e:
        xcpt.append(filterMessage({\
             'name': 'runXML',
             'msg': 'add extract object to the list'}, e, bypass))
#        continue  # bypass the rest of the for loop
        return
    # ~~ Step 2. Python code ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if len(casting.findall("python")) > 1:
        raise Exception([{\
            'name': 'runXML',
            'msg': 'you can only have one python key in cast referenced: '+\
                     cast.tasks["xref"]}])
    if len(casting.findall("python")) > 0:
        code = casting.findall("python")[0]
        try:
            cast.addPythonTask(code)
        except Exception as e:
            xcpt.append(filterMessage({\
                 'name': 'runXML',
                 'msg': 'add python code to the list'}, e, bypass))
#            continue  # bypass the rest of the for loop
            return
    # ~~ Step 3. Return statement ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if len(casting.findall("return")) > 1:
        raise Exception([{\
            'name': 'runXML',
            'msg': 'you can only have one return key in cast referenced: '+\
                     cast.tasks["xref"]}])
    if len(casting.findall("return")) > 0:
        code = casting.findall("return")[0]
        try:
            cast.addReturnTask(code)
        except Exception as e:
            xcpt.append(filterMessage({\
                 'name': 'runXML',
                 'msg': 'add return statement to the list'}, e, bypass))
#            continue  # bypass the rest of the for loop
            return
    # ~~ Step 2. Variables ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for vari in casting.getchildren():
        if vari.tag in ['python', 'return']:
            continue
        if vari.tag in cast.tasks:
            raise Exception([{\
                 'name': 'runXML',
                 'msg': 'The variable {} is cast more than once in {}'\
                          .format(vari.tag, cast.tasks["xref"])}])
        try:
            index, namex = cast.addVariableTask(vari, vari.tag)
            target = cast.tasks[namex][index]["target"]
        except Exception as e:
            xcpt.append(filterMessage({\
                  'name': 'runXML',
                  'msg': 'add variable to the list'}, e, bypass))
            continue  # bypass the rest of the for loop
        # ~~> just casting, no specific targets
        if target == '':
            cast.tasks[namex][index].update({\
                 'fileName': {},
                 'target': cast.tasks["xref"]})
            continue
        # ~~> round up targets and their configurations looking in exes and
        # does
        xref = target
        src = ''
        if len(target.split(':')) > 1:
            xref, src = target.split(':')
        xdid = ''
        for did in cast.dids:
            if xref in cast.dids[did].keys():
                xdid = did
        if xdid != '':
            if src not in caster.obdata.keys():
                raise Exception([{\
                     'name': 'runXML',
                     'msg': 'did not already cast variable ' + src + \
                              ' wihtin ' + xref}])
            layers = {}
            for cfgname in xmlConfig:
                # TODO: maybe you do not need xref
                layers.update({cfgname: [[xref + ':' + src], '', '']})
            if layers != {}:
                cast.targetSubTask(layers, index, namex)
            continue  # try finding the next variable
        for did in save.dids:
            if xref in save.dids[did].keys():
                xdid = did
        # saved files can be reopened as target to do something else
        if xdid != '':
            # TODO: 'saveas' may not be correct
            target = xref + '.' + save.dids[xdid][xref]['saveas']
            if save.dids[xdid][xref]["where"] != '':
                if path.exists(path.join(\
                        save.dids[xdid][xref]["where"], target)):
                    findlayer = {}
                    t = path.splitext(path.basename(target))[1].lower()[1:]
                    for cfgname in xmlConfig:
                        findlayer.update({cfgname:\
                            [[path.join(save.dids[xdid][xref]["where"],\
                                        target)], '', t]})
                    cast.targetSubTask(findlayer, index, namex)
                else:
                    raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'could not find reference to extract the cast: '+\
                            target + ' where '+\
                            cast.tasks[namex][index]["where"]}])
            elif path.exists(path.join(save.path, target)):
                findlayer = {}
                t = path.splitext(path.basename(target))[1].lower()[1:]
                for cfgname in xmlConfig:
                    findlayer.update({\
                            cfgname: [[path.join(save.path, target)], '', t]})
                cast.targetSubTask(findlayer, index, namex)
            continue  # try finding the next variable
        if xref in do.dids:
            layers = {}
            oneFound = False
            for cfgname in xmlConfig:
                if rankdont == 1:
                    continue
                if gcd(rankdont, rankdo) == 1:
                    continue
                if cfgname not in do.dids[xref]:
                    continue
                oneFound = True
                findlayer = findTargets(do.dids[xref][cfgname], src)
                if findlayer != []:
                    layers.update({cfgname: findlayer})
            if oneFound and layers == {}:
                raise Exception([{\
                     'name': 'runXML',
                     'msg': 'could not find reference to cast the '\
                              'action: {}:{}'.format(xref, src)}])
            else:
                cast.targetSubTask(layers, index, namex)
            continue  # try finding the next variable
        if src == '':
            if cast.tasks["where"] != '':
                if path.exists(path.join(cast.tasks["where"], target)):
                    findlayer = {}
                    t = path.splitext(path.basename(target))[1].lower()[1:]
                    for cfgname in xmlConfig:
                        findlayer.update({cfgname:\
                            [[path.join(cast.tasks["where"], target)],\
                              '', t]})
                    cast.targetSubTask(findlayer, index, namex)
                else:
                    raise Exception([{\
                      'name': 'runXML',
                      'msg': 'could not find reference to extract the cast: '+\
                                 target + ' where ' + cast.tasks["where"]}])
            elif path.exists(path.join(cast.path, target)):
                findlayer = {}
                t = path.splitext(path.basename(target))[1].lower()[1:]
                for cfgname in xmlConfig:
                    findlayer.update({cfgname:\
                        [[path.join(cast.path, target)], '', t]})
                cast.targetSubTask(findlayer, index, namex)
            else:
                raise Exception([{\
                    'name': 'runXML',
                    'msg': 'could not find reference to cast: ' + target}])
    cast.update(cast.tasks)
    if xcpt != []:
        raise Exception({\
             'name': 'runXML',
             'msg': 'looking at casting in xmlFile: ' + xmlFile,
             'tree': xcpt})
    # ~~ Matrix distribution by casting types ~~~~~~~~~~~~~~~~~~~~
    # /!\ you can only have one of them per variable
    xref = cast.tasks['xref']
    task = cast.dids[typeCast][xref]
    print('     +> reference: ' + xref + ' of type ' + typeCast)
    # now done with strings as arrays proved to be too challenging
    xvars = ''
    for var in task["vars"]:
        if task['config'] == 'together':
            raise Exception([{\
                'name': 'runXML',
                'msg': 'could not have more than one configuration at '\
                         'a time for casting: ' + var['xref']}])
        elif task['config'] == 'distinct':
            raise Exception([{\
                'name': 'runXML',
                'msg': 'could not have more than one configuration at a '\
                         'time for casting: ' + var['xref']}])
        elif task['config'] == 'oneofall':
            xys = []
            if var['fileName'] != {}:
                cfg = list(var['fileName'])[0]
            else:
                cfg = '-'
            for x in xvars.split('|'):
                xys.append((x + ';' + cfg).strip(';'))
            xvars = '|'.join(xys)
        else:
            xys = []
            if var['fileName'] != {}:
                if task['config'] in var['fileName']:
                    for x in xvars.split('|'):
                        xys.append((x + ';' + task['config']).strip(';'))
            else:
                for x in xvars.split('|'):
                    xys.append((x + ';' + '-').strip(';'))
            xvars = '|'.join(xys)
    # ~~> First, loading the user python (this is not executing anything
    # yet ...)
    if 'python' in cast.tasks:
        exec(cast.tasks['python'])
    # ~~> Second, casting and extracting data
#    nbFile = 0
    avars = xvars.split('|')
    for cfglist in avars:
        # ~~> Cast all variables
        for var, cfgs in zip(task["vars"], cfglist.split(';')):
            for cfg in cfgs.split(':'):
                if var['fileName'] != {}:
                    # you just need one for a cast
                    cfg = list(var['fileName'])[0]
                # more practical than a dict {'support':None, 'values':None}
                space[var['xref']] = Namespace()
                if var['fileName'] != {} and var['fileName'][cfg][0] != []:
                    fileName = var['fileName'][cfg]
                    var.update({'file': fileName[0][0]})
                    # TODO: Better handling of the error in cast
                    try:
                        caster.add(fileName[2], var)
                        space[var['xref']] = caster.get(fileName[2], var)
                    except Exception as e:
                        print('            > will ignore this for now. {}'\
                              .format(var['xref']))
                        space[var['xref']] = fileName[0][0]
                else:
                    local_space = space.copy()
                    local_space.update(locals())
                    r = eval(var["vars"], globals(), local_space)
                    # The returned value should be a tuple
                    if type(r) != type(()):
                        raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'The result of the function ' + \
                            var["vars"] + ' for ' + cast.tasks["xref"] + \
                            ' should be a tuple 4 arguments: '\
                            'time,names,support,values'}])
                    # The return value should be of dimension 4
                    if len(r) != 4:
                        raise Exception([{\
                            'name': 'runXML',\
                            'msg': 'The result of the function ' + var["vars"]+\
                            ' for ' + cast.tasks["xref"] + \
                            ' should have 4 arguments: '\
                            'time,names,support,values'}])
                    time, names, support, values = r
#                    caster.set(var['xref'], Values({\
                    caster.set(var['xref'], Namespace(**{\
                            'support': support,
                            'values': values,
                            'names': names,
                            'time': time}))
                    space[var['xref']].support = support
                    space[var['xref']].values = values
                    space[var['xref']].names = names
                    space[var['xref']].time = time
    # ~~> Last but not least, validating
    report.update({'updt': True})
    if 'return' not in cast.tasks:
        report.update({'fail': False,
                       'warn': False,
                       'value': 0,
                       'title': 'My Work is done'})
    else:
        for var in cast.tasks['return']:
            if var in ['fail', 'warn', 'value']:
                r = eval(cast.tasks['return'][var], globals(), space)
                report.update({var: r})
                print('          - cast: ' + var + ' = ' + repr(r) + \
                        ' ( expression: ' + cast.tasks['return'][var] + ' )')
                # if epsilon was reached then we crash
                if var in ['fail'] and r:
                    # only one item here
                    raise Exception([{\
                        'name':'runXML',
                        'msg':'Epsilon was reached for the test case with "'\
                                + cast.tasks['return'][var] + '"'}])
            else:
                report.update({var: cast.tasks['return'][var]})
        report.update({'title': cast.tasks['return']['fail']})
    if xcpt != []:
        raise Exception({\
            'name': 'runXML',
            'msg': 'looking at casting in xmlFile: ' + xmlFile,
            'tree': xcpt})
    oneFound = False
    for i in range(len(reports)):
        # /!\ You are sure there is one xref (?)
        if reports[i]['xref'] == report['xref']:
            reports[i] = report
            oneFound = True
    if not oneFound:
        reports.append(report)
    return reports, xcpt, space
