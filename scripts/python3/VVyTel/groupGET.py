r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief
"""
# -*- coding: utf-8 -*-
# _____                                    ___________________________________
# ____/ Secondary Class groupGET /__________________________________/
#
from copy import deepcopy
from os import path
from VVyTel.GROUPS import GROUPS
###############################################################################
class groupGET(GROUPS):
    """
    Class using GROUPS class as argument.
    """
    availkeys = deepcopy(GROUPS.availkeys)
    availkeys.update({'path': '',
                      'safe': '',
                      'cfg': '',
                      "time": '[-1]',
                      "extract": '',
                      "sample": '',
                      "vars": '',
                      'saveas': '',
                      "target": '',
                      "do": '',
                      "rank": '',
                      "deprefs": '',
                      "outrefs": '',
                      "where": '',
                      "type": '',
                      "config": 'distinct'})
    groupkeys = deepcopy(GROUPS.groupkeys)
    groupkeys.update({"vars": '',
                      "time": '',
                      "extract": '',
                      "sample": '',
                      "config": '',
                      "where": ''})
    avaylkeys = deepcopy(GROUPS.avaylkeys)
    avaylkeys.update({"title": '', "target": '', "deco": ''})
###############################################################################
    def __init__(self, xmlFile, title='', bypass=True):
        """
        Initialize variables.
        """
        GROUPS.__init__(self, title, bypass)
        # those you reset
        self.path = path.dirname(xmlFile)
        self.safe = self.path
        self.order = []
###############################################################################
    def addGroup(self, draw, rank=''):
        """
        Adds draw to rank.
        """
        GROUPS.addGroup(self, draw)
        self.active['path'] = self.path
        self.active['safe'] = self.safe
        if self.dids[self.active['type']][self.tasks["xref"]]['rank'] == '':
            self.dids[self.active['type']][self.tasks["xref"]]['rank'] = rank
        if self.dids[self.active['type']][self.tasks["xref"]]['rank'] == '':
            self.dids[self.active['type']][self.tasks["xref"]]['rank'] = '953'
        self.dids[self.active['type']][self.tasks["xref"]]['rank'] = \
                int(self.dids[self.active['type']][self.tasks["xref"]]['rank'])
        self.order.append(self.tasks["xref"])
###############################################################################
    def distributeDeco(self, subtask):
        """
        Distributes decoration.
        """
        vrs = subtask["vars"].split(';')
#        for i in range(len(vrs)):
#            if ':' not in vrs[i]:
#                vrs[i] = vrs[i] + ':xyz'  # :xyz is not used
        for i, val in enumerate(vrs):
            if ':' not in val:
                vrs[i] = val + ':xyz'  # :xyz is not used
        subtask["vars"] = ';'.join(vrs)
        return subtask
