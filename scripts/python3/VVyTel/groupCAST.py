r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# -*- coding: utf-8 -*-
from copy import deepcopy
from os import path
from VVyTel.GROUPS import GROUPS
###############################################################################
class groupCAST(GROUPS):
    """
    Class using GROUPS class as argument.
    """
    availkeys = deepcopy(GROUPS.availkeys)
    availkeys.update({'path': '',
                      'safe': '',
                      'cfg': '',
                      "time": '[-1]',
                      "extract": '',
                      "vars": [],
                      "sample": '',
                      "target": '',
                      "rank": '',
                      "deprefs": '',
                      "outrefs": '',
                      "where": '',
                      "type": '',
                      "config": 'oneofall'})
    groupkeys = deepcopy(GROUPS.groupkeys)
    groupkeys.update({"vars": '',
                      "time": '',
                      "extract": '',
                      "sample": '',
                      "config": '',
                      "where": '',
                      "type": ''})
    avaylkeys = deepcopy(GROUPS.avaylkeys)
    avaylkeys.update({"title": '', "target": ''})
###############################################################################
    def __init__(self, xmlFile, title='', bypass=True):
        """
        Initialize variables.
        """
        GROUPS.__init__(self, title, bypass)
        # those you reset
        self.path = path.dirname(xmlFile)
        self.safe = self.path
###############################################################################
    def addCast(self, cast, rank=''):
        """
        Adds cast.
        """
        GROUPS.addGroup(self, cast)
        self.active['path'] = self.path
        self.active['safe'] = self.safe
        if self.dids[self.active['type']][self.tasks["xref"]]['rank'] == '':
            self.dids[self.active['type']][self.tasks["xref"]]['rank'] = rank
        if self.dids[self.active['type']][self.tasks["xref"]]['rank'] == '':
            self.dids[self.active['type']][self.tasks["xref"]]['rank'] = '953'
        self.dids[self.active['type']][self.tasks["xref"]]['rank'] = \
                  int(self.dids[self.active['type']][self.tasks["xref"]]['rank'])
###############################################################################
    def addPythonTask(self, code, nametask='python'):
        """
        Adds code to 'python' task.
        """
        self.tasks.update({nametask: code.text})
###############################################################################
    def addReturnTask(self, code, nametask='return'):
        """
        Adds code to 'return' task.
        """
        self.tasks.update({nametask: {}})
        for key in code.attrib:
            self.tasks[nametask].update({key: code.attrib[key]})
###############################################################################
    def addVariableTask(self, code, nametask):
        """
        Adds code to any task.
        """
        subtasks = {'xref': nametask}
        for key in self.groupkeys:
            subtasks.update({key: self.tasks[key]})
        for key in self.avaylkeys:
            subtasks.update({key: self.avaylkeys[key]})
        for key in code.attrib:
            subtasks.update({key: code.attrib[key]})
        self.tasks['vars'].append(subtasks)
        return len(self.tasks['vars']) - 1, 'vars'
###############################################################################
    def update(self, d):
        """
        """
        self.dids[self.active["type"]][self.active["xref"]].update(d)
