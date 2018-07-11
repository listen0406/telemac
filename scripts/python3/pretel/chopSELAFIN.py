r"""@author Sebastien E. Bourban

"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import numpy as np
# ~~> dependencies towards other modules
# ~~> dependencies towards other modules
from formats.PARAFINS import PARAFINS
from formats.parserSELAFIN import subsetVariablesSLF

class chopSELAFIN(PARAFINS):

    chopFrom = 0
    chopStep = 1
    chopStop = -1

    def __init__(self, f, times=None, vrs=None, root=None):
        PARAFINS.__init__(self, f, root)
        if vrs != None:
            self.updateVARS(vrs)
        if times != None:
            tfrom, tstep, tstop = times
            self.updateTIMES(tfrom, tstep, tstop)

    def updateVARS(self, vrs):
        ALLVARS = self.slf.VARNAMES
        ALLVARS.extend(self.slf.CLDNAMES)
        ALLUNITS = self.slf.VARUNITS
        ALLUNITS.extend(self.slf.CLDUNITS)
        self.slf.VARINDEX = subsetVariablesSLF(vrs, ALLVARS)[0]
        NBV1 = 0
        VARNAMES = []
        VARUNITS = []
        NBV2 = 0
        CLDNAMES = []
        CLDUNITS = []
        for i in self.slf.VARINDEX:
            if i <= self.slf.NBV1:
                NBV1 += 1
                VARNAMES.append(ALLVARS[i])
                VARUNITS.append(ALLUNITS[i])
            else:
                NBV2 += 1
                VARNAMES.append(ALLVARS[i])
                VARUNITS.append(ALLUNITS[i])
        self.slf.NBV1 = NBV1
        self.slf.VARNAMES = VARNAMES
        self.slf.VARUNITS = VARUNITS
        self.slf.NBV2 = NBV2
        self.slf.CLDNAMES = CLDNAMES
        self.slf.CLDUNITS = CLDUNITS

    def updateTIMES(self, tfrom, tstep, tstop): # /!\ starts from 0!
        if tfrom > 0:
            tfrom -= 1
        if tstop > 0:
            tstop -= 1
        ltime = len(self.slf.tags['times'])
        if tstop < 0:
            tstop = max(0, ltime+tstop)
        if tfrom < 0:
            tfrom = max(0, ltime+tfrom)
        tfrom = min(ltime-1, tfrom)
        tstop = max(min(ltime-1, tstop), tfrom)
        self.chopFrom = tfrom
        self.chopStep = max(1, tstep)
        self.chopStop = tstop
        ATt = []
        ATs = []
        for t in range(ltime)[self.chopFrom:self.chopStop+1:self.chopStep]:
            ATs.append(self.slf.tags['times'][t])
            ATt.append(self.slf.tags['cores'][t])
        self.slf.tags['times'] = np.asarray(ATs)
        self.slf.tags['cores'] = ATt

