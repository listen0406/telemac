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
from formats.SELAFIN import SELAFIN
from utils.progressbar import ProgressBar
from pretel.meshes import subdivideMesh4

class subSELAFIN(SELAFIN): # TODO with 3D

    def __init__(self, f):
        SELAFIN.__init__(self, f)
        self.IKLE2, self.MESHX, self.MESHY, self.IPOB2, \
                  self.INTERP, self.INTERP3 = \
                        subdivideMesh4(self.IKLE2, self.MESHX, self.MESHY)

    def putContent(self, fileName):
        # ~~> Doubling the number of NPLAN
        nplo = self.NPLAN
        if self.NPLAN > 1:
            self.NPLAN = 2 * self.NPLAN - 1
        npln = self.NPLAN
        if self.IPARAM[6] > 1:
            self.IPARAM[6] = self.NPLAN
        # ~~> Getting the new size of NPOIN2 from MESHX
        np2o = self.NPOIN2
        self.NPOIN2 = len(self.MESHX)
        np2n = self.NPOIN2
        # ~~> Setting the new size of NPOIN3
        np3o = self.NPOIN3
        self.NPOIN3 = self.NPLAN * self.NPOIN2
        np3n = self.NPOIN3
        # ~~> Getting the new size of NELEM2 from self.IKLE2
        nel2o = self.NELEM2
        self.NELEM2 = len(self.IKLE2)
        nel2n = self.NELEM2
        # ~~> Setting the new size of NELEM3
        nel3o = self.NELEM3
        if self.NPLAN > 1:
            self.NELEM3 = (self.NPLAN-1)*self.NELEM2
        else:
            self.NELEM3 = self.NELEM2
        nel3n = self.NELEM3
        # ~~> Connecting
        if self.NPLAN > 1:
            self.IPOB3 = np.ravel(np.add(np.repeat(self.IPOB2, self.NPLAN)\
                                                  .reshape((self.NPOIN2, self.NPLAN)),
                                                  self.NPOIN2*np.arange(self.NPLAN)).T)
            self.IKLE3 = np.repeat(self.NPOIN2*np.arange(self.NPLAN-1),
                                          self.NELEM2*self.NDP3)\
                            .reshape((self.NELEM2*(self.NPLAN-1), self.NDP3)) + \
                np.tile(np.add(np.tile(self.IKLE2, 2),
                                    np.repeat(self.NPOIN2*np.arange(2), self.NDP2)),
                          (self.NPLAN-1, 1))
        else:
            self.IPOB3 = self.IPOB2
            self.IKLE3 = self.IKLE2
        # ~~> Filing
        self.fole.update({'hook':open(fileName, 'wb')})
        self.fole['name'] = fileName
        self.appendHeaderSLF()
        pbar = ProgressBar(maxval=len(self.tags['times'])).start()
        # ~~> Time stepping
        varx = np.zeros((self.NVAR, self.NPOIN3), np.float32)
        for t in range(len(self.tags['times'])):
            self.appendCoreTimeSLF(t)
            self.NPOIN3 = np3o           #\
            vrs = self.getVALUES(t)     #|+ game of shadows
            self.NPOIN3 = np3n           #/
            # TODO:(JPC), convert to numpy calculations
            for iv in range(self.NVAR):
                for iplan in range(nplo):
                    nsize = 2*iplan*np2n
                    osize = iplan*np2o
                    varx[iv][0+nsize:np2o+nsize] = vrs[iv][0+osize:np2o+osize]
                    varx[iv][np2o+nsize:np2o+nsize+np2n-np2o] = \
                              np.sum(vrs[iv][self.INTERP+osize], axis=1)/2.
                for iplan in range(nplo-1):
                    varx[iv][(2*iplan+1)*np2n:(2*iplan+2)*np2n] = \
                              (varx[iv][2*iplan*np2n:(2*iplan+1)*np2n]+\
                                varx[iv][(2*iplan+2)*np2n:(2*iplan+3)*np2n])/2.
            self.appendCoreVarsSLF(varx)
            pbar.update(t)
        pbar.finish()
        self.fole['hook'].close()
