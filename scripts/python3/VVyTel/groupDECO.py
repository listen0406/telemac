r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# -*- coding: utf-8 -*-
# _____                                _____________________________________
# ____/ Secondary Class: DECO /____________________________________/
#
from os import path
from copy import deepcopy
from VVyTel.GROUPS import GROUPS
###############################################################################
class groupDECO(GROUPS):
    """
    Class using GROUPS class as argument.
    """
    availkeys = deepcopy(GROUPS.availkeys)
    # availkeys.update(decoDefault) # depends on 1D, 2D or 3D plotting packages
    groupkeys = deepcopy(GROUPS.groupkeys)
    filtrkeys = {"title": '', "contact": '', "author": ''}
###############################################################################
    def __init__(self, xmlFile, title='', bypass=True):
        """
        Initialize variables.
        """
        GROUPS.__init__(self, title, bypass)
        # those you reset
        self.path = path.dirname(xmlFile)
        # those you need to see in the XML file
        self.active["deco"] = {}
###############################################################################
    def addDraw(self, deco):
        """
        Adds decoration.
        """
        GROUPS.addGroup(self, deco)
        self.active['path'] = self.path
###############################################################################
    def addLookTask(self, layer, nametask='look'):
        """
        Adds layer to 'look' task.
        """
        # self.avaylkeys = deepcopy(GROUPS.avaylkeys)
        self.avaylkeys = {}
        for key in layer.attrib:
            self.avaylkeys.update({key: layer.attrib[key]})
        return GROUPS.addSubTask(self, layer, nametask)
###############################################################################
    def addDataTask(self, layer, nametask='data'):
        """
        Adds layer to 'data' task.
        """
        self.avaylkeys = deepcopy(GROUPS.avaylkeys)
        self.avaylkeys.update(self.filtrkeys)
        return GROUPS.addSubTask(self, layer, nametask)
