r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# -*- coding: utf-8 -*-
from copy import deepcopy
from os import path
from ACTION import ACTION
###############################################################################
class actionGET(ACTION):
    """
    Function related to loading data in memory for future use.
    """
    availkeys = deepcopy(ACTION.availkeys)
    availkeys.update({'type': ''})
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
        self.active["xref"] = None
        self.active["type"] = None
    ###############################################################################
    def addAction(self, actions, rank=''):
        """
        Adds actions defined in input.
        """
        target = ACTION.addAction(self, actions, rank)
        self.active['path'] = self.path
        return target
    ###############################################################################
    def addCFG(self, cfgname, cfg):
        """
        Adds configuration name.
        """
        ACTION.addCFG(self, cfgname, cfg)
        self.active['path'] = self.path
        ACTION.updateCFG(self, {\
              "type": self.active["type"],
              "target": path.join(self.active['path'],
                                  self.active["target"])})
