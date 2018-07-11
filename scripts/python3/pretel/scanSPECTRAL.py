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
from pretel.scanSELAFIN import scanSELAFIN

class scanSPECTRAL(scanSELAFIN):

    def printHeader(self):
        scanSELAFIN.printHeader(self)
        nd = self.slf.NPOIN3-self.slf.NELEM3
        nf = self.slf.NPOIN3/nd
        print("FREQUENCIES "+str(nf)+" / min: [ "+str(self.slf.MESHY[0])+\
                "]  / max: [ "+str(self.slf.MESHY[self.slf.NPOIN3-nd])+"]")
        print(' '.join([repr(i) for i in self.slf.MESHY[0::nd]]))
        print("DIRECTIONS  "+str(nd)+" / angle: "+str(360./nd))

    def printCore(self, na):
        npoin3 = self.slf.NPOIN3
        nelem3 = self.slf.NELEM3
        for v in range(self.slf.NBV1):
            print("VARIABLE     : "+self.slf.VARNAMES[v])
            for t in range(len(self.slf.tags['times'])):
                VARSOR = self.slf.getVariablesAt(t, [self.slf.VARINDEX[v]])
                print("    / TIME: "+str(self.slf.tags['times'][t]))
                # na significant figures
                accuracy = np.power(10.0,
                                          -na+np.floor(np.log10(abs(np.max(VARSOR)))))
                print('\nFACTOR '+ str(accuracy))
                spe = np.reshape(np.array((VARSOR/accuracy), dtype=np.int),
                                      (npoin3/(npoin3-nelem3), -1)) # by frequency
                for s in spe:
                    print(' '.join([repr(i).rjust(na+1) for i in s]))
                print('\n')
        for v in range(self.slf.NBV2):
            print("CLANDESTINE  : "+str(self.slf.CLDNAMES[v]))
            for t in range(len(self.slf.tags['times'])):
                VARSOR = self.slf.getVariablesAt(\
                          t, [self.slf.VARINDEX[v+self.slf.NBV1]])
                print("    / TIME: "+str(self.slf.tags['times'][t]))
                # na significant figures
                accuracy = np.power(10.0,
                                          -na+np.floor(np.log10(abs(np.max(VARSOR)))))
                print('\nFACTOR '+ str(accuracy))
                spe = np.reshape(np.array((VARSOR/accuracy), dtype=np.int),
                                      (npoin3/(npoin3-nelem3), -1)) # by frequency
                for s in spe:
                    print(' '.join([repr(i).rjust(na+1) for i in s]))
                print('\n')

