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
from pretel.alterSELAFIN import alterSELAFIN
from formats.parserSELAFIN import subsetVariablesSLF
from utils.progressbar import ProgressBar

class calcsSELAFIN(alterSELAFIN):

    def __init__(self, f, times=None, vrs=None, root=None):
        PARAFINS.__init__(self, f, root)
        self.calcs = []
        if times != None:
            tfrom, tstep, tstop = times
            alterSELAFIN.updateTIMES(self, tfrom, tstep, tstop)

    def calcWaterDepth(self):
        self.slf.VARNAMES.append("WATER DEPTH     ")
        self.slf.VARUNITS.append("M               ")
        self.slf.NBV1 += 1
        args = subsetVariablesSLF("FREE SURFACE;BOTTOM", self.slf.VARNAMES)[0]
        def calc(vrs, ivars):
            return [vrs[ivars[0]]-vrs[ivars[1]]]
        self.calcs.append([calc, args])

    def calcKineticEnergy(self):
        self.slf.VARNAMES.append("KINETIC ENERGY  ")
        self.slf.VARUNITS.append("?               ")
        self.slf.NBV1 += 1
        args = subsetVariablesSLF("VELOCITY U;VELOCITY V", self.slf.VARNAMES)[0]
        def calc(vrs, ivars):
            var1 = np.square(vrs[ivars[0]])
            var2 = np.square(vrs[ivars[1]])
            return [np.power(var1+var2, (3.0/2.0))]
        self.calcs.append([calc, args])

    def putContent(self, fileName):
        self.slf.fole.update({'hook': open(fileName, 'wb')})
        self.slf.file['name'] = fileName
        pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
        self.slf.appendHeaderSLF()
        # ~~> Time stepping
        for t in range(len(self.slf.tags['times'])):
            self.slf.appendCoreTimeSLF(t)
            vrs = self.getPALUES(t)
            self.slf.appendCoreVarsSLF(vrs)
            for fct, args in self.calcs:
                self.slf.appendCoreVarsSLF(fct(vrs, args))
            pbar.update(t)
        pbar.finish()
        self.slf.fole['hook'].close()
