r"""@author Sebastien E. Bourban

"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from os import path
import numpy as np
from argparse import ArgumentParser, RawDescriptionHelpFormatter
# ~~> dependencies towards other modules
# ~~> dependencies towards other modules
from formats.PARAFINS import PARAFINS
from pretel.chopSELAFIN import chopSELAFIN

# /!\ does not support PARAFINS yet -- because of the print order of print Core
class scanSELAFIN(chopSELAFIN):

    def __init__(self, f, times=None, vrs=None):
        PARAFINS.__init__(self, f)
        if vrs != None:
            chopSELAFIN.updateVARS(self, vrs)
        if times != None:
            tfrom, tstep, tstop = times
            chopSELAFIN.updateTIMES(self, tfrom, tstep, tstop)

    def printHeader(self):
        if self.slf.file['endian'] == ">":
            print('This file appears to be coded in "big endian"')
        else:
            print('This SELAFIN file appears to be coded in "little endian"')
        if self.slf.file['float'] == ('f', 4):
            print(5*' '+'and the floats are assumed to be SINGLE PRECISION\n')
        else:
            print(5*' '+'and the floats are assumed to be DOUBLE PRECISION\n')
        print("TITLE        :    <{}>".format(self.slf.TITLE))
        if self.slf.IPARAM[9] == 1:    # /!\ needs proper formatting
            print("DATE / TIME  : "+ \
                str(self.slf.DATETIME[2])+"-"+\
                str(self.slf.DATETIME[1])+"-"+\
                str(self.slf.DATETIME[0])+" "+ \
                str(self.slf.DATETIME[3])+":"+\
                str(self.slf.DATETIME[4])+":"+\
                str(self.slf.DATETIME[5]))
        if len(self.slf.VARNAMES) > 0:
            print("VARIABLES    :\n   - " + \
                    "\n   - ".join(v+u for v, u in zip(self.slf.VARNAMES,
                                                                  self.slf.VARUNITS)))
        if len(self.slf.CLDNAMES) > 0:
            print("CLANDESTINES :\n   - " +
                    "\n   - ".join(v+u for v, u in zip(self.slf.CLDNAMES,
                                                                  self.slf.CLDUNITS)))
        print("NUMBERs      :")
        print("   - NPLAN* = "+str(self.slf.IPARAM[6])+"\n   - NPTFR* = "+\
                str(self.slf.IPARAM[7])+"\n   - IFACE* = "+str(self.slf.IPARAM[8]))
        print("   - NELEM3 = "+str(self.slf.NELEM3)+"\n   - NPOIN3 = "+\
                str(self.slf.NPOIN3)+"\n   - NDP3   = "+str(self.slf.NDP3)+\
                "\n   - NPLAN  = "+str(self.slf.NPLAN))
        if self.slf.NPLAN > 1:
            print("   - NELEM2 = "+str(self.slf.NELEM2)+"\n   - NPOIN2 = "+\
                    str(self.slf.NPOIN2)+"\n   - NDP2   = "+str(self.slf.NDP2))
        if self.slf.NPOIN2 > 0:
            print("MESH         : / min: [ "+str(np.min(self.slf.MESHX))+";"+\
                    str(np.min(self.slf.MESHY))+"]  / max: [ "+\
                    str(np.max(self.slf.MESHX))+";"+str(np.max(self.slf.MESHY))+"]")
        print("ARRAYs       :")
        print("   - IKLE  : / min: [ "+str(np.min(self.slf.IKLE3)+1)+\
                "]  / max: [ "+str(np.max(self.slf.IKLE3)+1)+"] "+\
                repr(self.slf.IKLE3+1))
        print("   - IPOBO : / min: [ "+str(np.min(self.slf.IPOB3))+\
                "]  / max: [ "+str(np.max(self.slf.IPOB3))+"] "+\
                repr(self.slf.IPOB3))

    def printCore(self):
        for v in range(self.slf.NBV1):
            print("VARIABLE     : "+self.slf.VARNAMES[v])
            for t in range(len(self.slf.tags['times'])):
                VARSOR = self.slf.getVariablesAt(t, [self.slf.VARINDEX[v]])
                if self.slf.NPOIN2 > 0:
                    print("    / TIME: "+str(self.slf.tags['times'][t])+\
                            "/ min:"+str(np.min(VARSOR[0]))+"/ max:"+\
                            str(np.max(VARSOR[0])))
        for v in range(self.slf.NBV2):
            print("CLANDESTINE  : "+self.slf.CLDNAMES[v])
            for t in range(len(self.slf.tags['times'])):
                idx = v+self.slf.NBV1
                VARSOR = self.slf.getVariablesAt(t, [self.slf.VARINDEX[idx]])
                if self.slf.NPOIN2 > 0:
                    print("    / TIME: "+str(self.slf.tags['times'][t])+\
                            "/ min:"+str(np.min(VARSOR[0]))+"/ max:"+\
                            str(np.max(VARSOR[0])))

    def printTimeSummary(self):
        print("NUMBER OF TIMES : "+str(len(self.slf.tags['times'])))
        print("FIRST TIME STEP : "+str(self.slf.tags['times'][0]))
        print("LAST TIME STEP  : "+\
                str(self.slf.tags['times'][len(self.slf.tags['times'])-1]))
        if len(self.slf.tags['times']) > 1:
            times = self.slf.tags['times']
            print("TIME STEP       : "+ \
            str((times[len(times)-1] - times[0]) / (len(times)-1)))
        else:
            print("ONLY ONE TIME FRAME")

