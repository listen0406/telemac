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

class transfSELAFIN(alterSELAFIN):

    def __init__(self, f, times=None, vrs=None, root=None, points=None):
        PARAFINS.__init__(self, f, root)
        self.calcs = []
        # ~~> history has no impact on potential resampling of
        #     self.slf.tags['times']
        if times == (1, 1, -1):
            self.history = np.arange(2006.07, 2108.75, 0.34, dtype=float)
        else:
            tfrom, tstep, tstop = times
            self.history = np.arange(tfrom, tstop, tstep, dtype=float)
        # ~~> extraction restricted to points
        if points != None:
            pass

    def calcFreeSurfaceFromARTEMIS(self):
        # ~~> Dependencies
        #     needs all the components to recreate the free surface signal
        args = range(self.slf.NBV1)
        # ~~> New variable name
        calcs = {'vars':[["WAVE SURFACE    ", "M               "]]}
        # ~~> Initial value 0
        def init(vrs, ivars, t0, ti):
            return [np.zeros(self.slf.NPOIN3, dtype=np.float64)]
        calcs.update({'init':(init, args)})
        # ~~> Computation of free surface
        def calc(vrs, ivars, ttime, ti, lastt, vari):
            # work in double precision
            vars64 = np.asarray(vrs, dtype=np.float64)
            for dirN in range(len(vars64)//2):
                # dfr is an artefact to avoid phase locking
                dfr = np.float64(0.04/ti)*np.float64(dirN+1-(len(vars64)//2+1)/2)
                for ipoin in range(self.slf.NPOIN3):
                    vari[0][ipoin] += vars64[ivars[2*dirN]][ipoin] \
                                      * np.cos(-2.0*np.pi*np.float64(1.0/ti+dfr)*\
                                               np.float64(ttime)+\
                                               vars64[ivars[2*dirN+1]][ipoin]) \
                                        / (2.0*np.sqrt(2.0))
            return vari

        calcs.update({'calc':(calc, args)})
        # ~~> Conclusion step
        def stop(t0, ti, vari):
            return vari
        calcs.update({'stop':stop})
        # ~~> Store
        self.calcs.append(calcs)

    def putContent(self, fileName):
        # ~~> Output file header
        self.slf.fole.update({'hook': open(fileName, 'wb')})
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

        # ~~> Time stepping
        print('\n      > Input signal based on:')
        print('      - '+str(self.slf.NVAR/2)+' direction(s)')
        print('      - for the following periods:'+repr(self.slf.tags['times']))
        # ~~> Time stepping
        print('\n      > Going through time ('+str(len(self.history))+\
                'time steps) :')
        pbar = ProgressBar(maxval=len(self.history)).start()

        for ti in range(len(self.history)):
            ttime = self.history[ti]
            #pbar.write('         - '+str(ttime)+' s',ti)
            # ~~> Initialise vari to 0 for each time step
            vari = []
            t0 = self.slf.tags['times'][0]
            for calc, icalc in zip(self.calcs, range(len(self.calcs))):
                fct, args = calc['init']
                vari.append(fct(vari, args, t0, t0))
            # ~~> Sweeps through wave periods, adding up all components of
            # free surface into "vari" for a given time
            #     in this particular case self.slf.tags['times'] holds
            #     wave periods, not times
            for tp in range(len(self.slf.tags['times'])):
                vrs = self.getPALUES(tp)
                for calc, icalc in zip(self.calcs, range(len(self.calcs))):
                    fct, args = calc['calc']
                    times = self.slf.tags['times']
                    vari[icalc] = fct(vrs, args, ttime, times[tp],
                                            times[len(times)-1], vari[icalc])
            # ~~> Print time record
            self.slf.appendCoreTimeSLF(float(ttime))
            for calc, icalc in zip(self.calcs, range(len(self.calcs))):
                fct = calc['stop']
                self.slf.appendCoreVarsSLF(fct(t0, ttime, vari[icalc]))
            pbar.update(ti)

        pbar.finish()
        self.slf.fole['hook'].close()
