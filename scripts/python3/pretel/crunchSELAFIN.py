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
from utils.progressbar import ProgressBar
from formats.parserSELAFIN import subsetVariablesSLF

class crunchSELAFIN(alterSELAFIN):

    def __init__(self, f, times=None, vrs=None, root=None):
        PARAFINS.__init__(self, f, root)
        self.calcs = []
        if times != None:
            tfrom, tstep, tstop = times
            alterSELAFIN.updateTIMES(self, tfrom, tstep, tstop)

    def calcPeakTimeModuloM2(self):
        # ~~> Dependancies
        args = subsetVariablesSLF("FREE SURFACE", self.slf.VARNAMES)[0]
        # ~~> New variable name
        calcs = {'vars':[["TIME OF PEAK    ", "H               "],
                              ["SURFACE AT PEAK ", "M               "]]}
        # ~~> Initial value for new variable
        def init(vrs, ivars, t0, ti):
            return [np.zeros(self.slf.NPOIN3, dtype=np.float32),
                      np.zeros(self.slf.NPOIN3, dtype=np.float32)]
        calcs.update({'init':(init, args)})
        # ~~> Calculation for new variable
        def calc(vrs, ivars, t0, ti, vari):
            for ipoin in range(self.slf.NPOIN3):
                if vrs[ivars[0]][ipoin] > vari[1][ipoin]:
                    # Modulo M2 (this could be an argument)
                    vari[0][ipoin] = ((ti-t0)/3600.0)%12.42
                    vari[1][ipoin] = vrs[ivars[0]][ipoin]
            return vari
        calcs.update({'calc':(calc, args)})
        # ~~> Conclusion step for new variable
        def stop(t0, ti, vari):
            return vari
        calcs.update({'stop':stop})
        # ~~> Store
        self.calcs.append(calcs)

    def calcSurfaceRange(self):
        # ~~> Dependancies
        args = subsetVariablesSLF("FREE SURFACE", self.slf.VARNAMES)[0]
        # ~~> New variable name
        calcs = {'vars':[["SURFACE RANGE   ", "M               "]]}
        # ~~> Initial value for new variable
        def init(vrs, ivars, t0, ti):
            return [np.array(vrs[ivars[0]], copy=True),
                      np.array(vrs[ivars[0]], copy=True)]
        calcs.update({'init':(init, args)})
        # ~~> Calculation for new variable
        def calc(vrs, ivars, t0, ti, vari):
            return [np.minimum(vrs[ivars[0]], vari[0]),
                      np.maximum(vrs[ivars[0]], vari[1])]
        calcs.update({'calc':(calc, args)})
        # ~~> Conclusion step for new variable
        def stop(t0, ti, vari):
            return [vari[1]-vari[0]]
        calcs.update({'stop':stop})
        # ~~> Store
        self.calcs.append(calcs)

    def calcResidualVelocity(self):
        # ~~> Dependancies
        args = subsetVariablesSLF("VELOCITY U;VELOCITY V", self.slf.VARNAMES)[0]
        # ~~> New variable name
        calcs = {'vars':[["RESIDUAL U      ", "M/S             "],
                              ["RESIDUAL V      ", "M/S             "]]}
        # ~~> Initial value for new variable
        def init(vrs, ivars, t0, ti):
            return [np.zeros(self.slf.NPOIN3, dtype=np.float32),
                      np.zeros(self.slf.NPOIN3, dtype=np.float32)]
        calcs.update({'init':(init, args)})
        # ~~> Calculation for new variable
        def calc(vrs, ivars, t0, ti, vari):
            vari[0] += vars[ivars[0]]
            vari[1] += vars[ivars[1]]
            return vari
        calcs.update({'calc':(calc, args)})
        # ~~> Conclusion step for new variable
        def stop(t0, ti, vari):
            return vari/(ti-t0)
        calcs.update({'stop':stop})
        # ~~> Store
        self.calcs.append(calcs)

    def calcMaximumSpeed(self):
        # ~~> Dependancies
        args = subsetVariablesSLF("VELOCITY U;VELOCITY V", self.slf.VARNAMES)[0]
        # ~~> New variable name
        calcs = {'vars':[["MAXIMUM SPEED   ", "M/S             "]]}
        # ~~> Initial value for new variable
        def init(vrs, ivars, t0, ti):
            return [np.zeros(self.slf.NPOIN3, dtype=np.float32)]
        calcs.update({'init':(init, args)})
        # ~~> Calculation for new variable
        def calc(vrs, ivars, t0, ti, vari):
            tmp = np.power(vrs[ivars[0]], 2)+np.power(vrs[ivars[1]], 2)
            return [np.maximum(vari[0], np.power(tmp, (1.0/2.0)))]
        calcs.update({'calc':(calc, args)})
        # ~~> Conclusion step for new variable
        def stop(t0, ti, vari):
            return vari
        calcs.update({'stop':stop})
        # ~~> Store
        self.calcs.append(calcs)

    def putContent(self, fileName):
        # ~~> Sweep through time steps, saving "vari"
        vari = []
        initiate = True
        pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
        t0 = self.slf.tags['times'][0]
        for t in range(len(self.slf.tags['times'])):
            vrs = self.getPALUES(t)
            if initiate:
                for calc, icalc in zip(self.calcs, range(len(self.calcs))):
                    fct, args = calc['init']
                    vari.append(fct(vrs, args, t0, self.slf.tags['times'][t]))
                initiate = False
            else:
                for calc, icalc in zip(self.calcs, range(len(self.calcs))):
                    fct, args = calc['calc']
                    vari[icalc] = fct(vrs, args, t0, self.slf.tags['times'][t],
                                            vari[icalc])
            pbar.update(t)
        pbar.finish()
        # ~~> Header
        self.slf.fole.update({'hook':open(fileName, 'wb')})
        self.slf.fole['name'] = fileName
        self.slf.NBV1 = 0
        self.slf.NBV2 = 0
        self.slf.VARNAMES = []
        self.slf.VARUNITS = []
        for calc in self.calcs:
            for cname, cunit in calc['vars']:
                self.slf.VARNAMES.append(cname)
                self.slf.VARUNITS.append(cunit)
                self.slf.NBV1 += 1
        self.slf.appendHeaderSLF()
        # ~~> Core
        self.slf.appendCoreTimeSLF(0)
        for calc, icalc in zip(self.calcs, range(len(self.calcs))):
            fct = calc['stop']
            # TODO: t is undefined here should it be len(self.slf.tags['times']) ?
            self.slf.appendCoreVarsSLF(fct(t0, t, vari[icalc]))
        self.slf.fole['hook'].close()
