r"""@author TELEMAC-MASCARET Consortium

"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
# ~~> dependencies towards other modules
# ~~> dependencies towards other modules
from formats.PARAFINS import PARAFINS
from pretel.chopSELAFIN import chopSELAFIN

class alterSELAFIN(chopSELAFIN):

    alterZp = 0
    alterZm = 1
    alterZnames = []

    def __init__(self, f, times=None, vrs=None, root=None):
        PARAFINS.__init__(self, f, root)
        if vrs != None:
            chopSELAFIN.updateVARS(self, vrs)
        if times != None:
            tfrom, tstep, tstop = times
            chopSELAFIN.updateTIMES(self, tfrom, tstep, tstop)

    def alterTITLE(self, title=None):
        if title != None:
            self.slf.TITLE = (title + 80*' ')[0:80]

    def alterDATETIME(self, date=None, time=None):
        if date != None:
            for i in range(3):
                self.slf.DATETIME[i] = int(date[2-i])
            self.slf.IPARAM[9] = 1
        if time != None:
            self.slf.DATETIME[3] = int(time[0])
            if len(time) > 1:
                self.slf.DATETIME[4] = int(time[1])
            if len(time) > 2:
                self.slf.DATETIME[5] = int(time[2])
            self.slf.IPARAM[9] = 1

    def alterVARS(self, vrs=None):
        if vrs != None:
            for vn in vrs.split(':'):
                v, n = vn.split('=')
                for iv in range(len(self.slf.VARNAMES)):
                    if v.lower() in self.slf.VARNAMES[iv].lower():
                        self.slf.VARNAMES[iv] = n.upper()
                for iv in range(len(self.slf.CLDNAMES)):
                    if v.lower() in self.slf.CLDNAMES[iv].lower():
                        self.slf.CLDNAMES[iv] = n.upper()

    def switchVARS(self):
        x = self.slf.VARINDEX[0:self.slf.NBV1]
        self.slf.VARINDEX = self.slf.VARINDEX[self.slf.NBV1:]
        self.slf.VARINDEX.extend(x)
        x = self.slf.NBV1
        self.slf.NBV1 = self.slf.NBV2
        self.slf.NBV2 = x
        x = self.slf.VARNAMES
        self.slf.VARNAMES = self.slf.CLDNAMES
        self.slf.CLDNAMES = x
        x = self.slf.VARUNITS
        self.slf.VARUNITS = self.slf.CLDUNITS
        self.slf.CLDUNITS = x

    def alterMESH(self, mX=1, pX=0, mY=1, pY=0):
        self.slf.MESHX = mX * self.slf.MESHX + pX
        self.slf.MESHY = mY * self.slf.MESHY + pY

    def alterTIMES(self, mT=1, pT=0):
        self.slf.tags['times'] = mT * self.slf.tags['times'] + pT

    def alterVALUES(self, vrs=None, mZ=1, pZ=0):
        self.slf.alterVALUES(vrs, mZ, pZ)
