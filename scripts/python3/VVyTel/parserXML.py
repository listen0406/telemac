r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
from __future__ import print_function
# _____             ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from os import path, chdir
try:
    # Available in python 3.5
    from math import gcd
except ImportError:
    from fractions import gcd
from utils.messages import filterMessage
from postel.caster import Caster
from VVyTel.groupDECO import groupDECO
from VVyTel.actionRUN import actionRUN
from VVyTel.groupPLOT import groupPLOT
from VVyTel.groupGET import groupGET
from VVyTel.groupCAST import groupCAST
from VVyTel.xml_action import xml_action
from VVyTel.xml_cast import xml_cast
from VVyTel.xml_save import xml_save
from VVyTel.xml_plot import xml_plot
# ~~> dependencies from within pytel/parsers
sys.path.append(path.join(path.dirname(sys.argv[0]), '..'))  # clever you !
####
# Import below not used but must be kept for XML calls
####
from VVyTel.math_xml_tools import mapdiff, checkval
###############################################################################
#    Global dictionnaries to avoid having to read these more than once
#    The keys are the full path to the dictionnaries and therefore
#        allows for <root> and <version> to change
DICOS = {}
# _____                            ________________________________________
# ____/ XML Parser Toolbox /_______________________________________/
#
"""
    Assumes that the directory ColourMaps is in root (i.e. ~root/pytel.)
"""
###############################################################################
def runXML(xmlFile, xmlConfig, reports, bypass, runOnly):
    xcpt = []  # try all keys for full report
    # ~~ Parse xmlFile ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    import xml.etree.ElementTree as XML
    f = open(xmlFile, 'r')
    xmlTree = XML.parse(f)  # may need to try first and report error
    xmlRoot = xmlTree.getroot()
    f.close()
    # ~~ Simplying Ranking ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    dodo = True
    # /!\ There is a lot more to dodo
    rank = '1'
    if "rank" in xmlRoot.keys():
        rank = xmlRoot.attrib["rank"]
    rankdo = int(rank)
    rankdont = 0
    one_cfg = list(xmlConfig.keys())[0]
    if xmlConfig[one_cfg]['options'].rank != '':
        rankdont = int(xmlConfig[one_cfg]['options'].rank)
    if rankdont == 1:
        dodo = False
    if gcd(rankdont, rankdo) == 1:
        dodo = False
    if not dodo:
        print('     > nothing to do here at this stage')
        return reports
    root = xmlConfig[one_cfg]['cfg']['root']
    pytel = xmlConfig[one_cfg]['cfg']['pytel']
    pwd = path.dirname(xmlFile)
    print('... interpreting XML test specification file: ' + \
            path.basename(xmlFile))
    # ~~ Decoration process ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #
    #     This needs to be developed further
    #
    title = ""
    dc = groupDECO(xmlFile, title, bypass)
    dc.addGroupType("deco")
    for decoing in xmlRoot.findall("deco"):
        # ~~ Step 1. Common check for keys ~~~~~~~~~~~~~~~~~~~~~~~~
        try:
            dc.addGroup(decoing)
        except Exception as e:
            xcpt.append(filterMessage({\
                 'name': 'runXML',
                 'msg': 'add deco object to the list'}, e, bypass))
            continue  # bypass the rest of the for loop
        # ~~ Step 2. Cumul looks ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if len(decoing.findall("look")) > 1:
            raise Exception([{\
                 'name': 'runXML',
                 'msg': 'you can only have one look in deco referenced: ' + \
                          dc.tasks["xref"]}])
        #if len(decoing.findall("look")) > 0:
        if decoing.findall("look"):
            look = decoing.findall("look")[0]
            try:
                dc.addLookTask(look)
                for i in range(len(dc.tasks["look"])):
                    for c in ["cmap", "cmaps", "colourbar"]:
                        if c in dc.tasks["look"][i].keys():
                            fileName = dc.tasks["look"][i][c]
                            if fileName.split('.')[-1] == 'xml':
                                if not path.exists(fileName) and \
                                    path.exists(path.join(pytel, 'postel',
                                                          'color_maps_xml',
                                                          fileName)):
                                    dc.tasks["look"][i][c] =\
                                    path.join(pytel, 'postel',
                                              'color_maps_xml', fileName)
                                else:
                                    raise Exception("... Could not access/read expected colour "
                                            "map file content: {}".format(fileName))
                                    
            except Exception as e:
                xcpt.append(filterMessage({\
                     'name': 'runXML',
                     'msg': 'add look to the list'}, e, bypass))
                continue  # bypass the rest of the for loop
        # ~~ Step 2. Cumul decos ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if len(decoing.findall("data")) > 1:
            raise Exception([{\
                    'name': 'runXML',
                    'msg': 'you can only have one data in deco referenced: ' +\
                             dc.tasks["xref"]}])
        #if len(decoing.findall("data")) > 0:
        if decoing.findall("data"):
            data = decoing.findall("data")[0]
            try:
                dc.addDataTask(data)
            except Exception as e:
                xcpt.append(filterMessage({\
                     'name': 'runXML',
                     'msg': 'add deco to the list'}, e, bypass))
                continue  # bypass the rest of the for loop
        dc.update(dc.tasks)
    if xcpt != []:
        raise Exception({\
                'name': 'runXML',
                'msg': 'looking at deco in xmlFile: ' + xmlFile,
                'tree': xcpt})
    # ~~ Looping logic in order of appearance ~~~~~~~~~~~~~~~~~~~~~~~
    do = actionRUN(xmlFile, title, bypass)
    save = groupGET(xmlFile, title, bypass)
    for typeSave in ["save1d", "save2d", "save3d"]:
        save.addGroupType(typeSave)
    plot = groupPLOT(xmlFile, title, bypass)
    for typePlot in ["plot1d", "plot2d", "plot3d", "plotpv"]:
        plot.addGroupType(typePlot)
    cast = groupCAST(xmlFile, title, bypass)
    cast.addGroupType("cast")
    # ~~> Create casts for future references
    caster = Caster({'object': {}, 'obdata': {}})
    # ~~ The new frontier ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    space = locals()
    for xmlChild in xmlRoot:
        chdir(pwd)
        # ~~ Main action process ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        #
        #     Whether an action is carried out or not, it is known through:
        #         xmlConfig[cfgname]['options'].todos
        #     CAS file will still be loaded to register various other files
        #         for possible subsequent extraction, plotting or analysis
        #     TODO: limit the number of path / safe duplication
        # _______________________________________________________//          \\
        # _______________________________________________________>> ACTION <<
        #                                                        \\          //
        # for action in xmlRoot.findall("action"):
        if xmlChild.tag == "action":
            reports, xcpt = xml_action(DICOS, bypass, dc, do, rank, reports, xcpt, xmlChild,\
                       xmlConfig, xmlFile)
            # _____________________________________________________//        \\
            # ______________________________________________________>> CAST <<
            #                                                      \\        //
        if xmlChild.tag[0:4] == "cast" and not runOnly:
            reports, xcpt, space = xml_cast(DICOS, bypass, cast, caster, dc, do, rank, rankdo,\
                     rankdont, reports, save, space, xcpt, xmlChild, xmlConfig,\
                     xmlFile)
            # _____________________________________________________//        \\
            # ______________________________________________________>> SAVE <<
            #                                                      \\        //
            # did has all the IO references and the latest sortie files
            # for extracting in xmlRoot.findall(typeSave):
        if xmlChild.tag[0:4] == "save" and not runOnly:
            reports, xcpt = xml_save(bypass, cast, caster, dc, do, rank, reports, save,\
                     typePlot, xcpt, xmlChild, xmlConfig, xmlFile)
            # _____________________________________________________//        \\
            # ______________________________________________________>> PLOT <<
            #                                                      \\        //
            # for ploting in xmlRoot.findall(typePlot):
        if xmlChild.tag[0:4] == "plot" and not runOnly:
            reports,xcpt = xml_plot(bypass, cast, caster, dc, do, plot, rank, rankdo, reports,\
                     save, xcpt, xmlChild, xmlConfig, xmlFile)
#    # ~~ Error management ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#    if xcpt != []:  # raise full failure report
#        raise Exception({\
#            'name': 'runXML',
#            'msg': 'in xmlFile: ' + xmlFile,
#            'tree': xcpt})
    # ~~ Final report summary ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    return reports
# _____                 ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#
__author__ = "Sebastien E. Bourban; Juliette C. Parisi; David H. Roscoe"
__date__ = "$2-Aug-2011 11:51:36$"
