"""
Contains the class SELAFINS
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import numpy as np
import sys

# ~~> dependencies towards other pytel/modules
from formats.SELAFIN import SELAFIN
from utils.progressbar import ProgressBar

class SELAFINS(object):
    """
    Class to handle multiple Serafin files
    It is to handle merge of files
    """

    def __init__(self):
        """
        Initialisation function
        """
        self.slfs = []
        self.slf = None
        self.suite = True
        self.merge = True

    def add(self, file_name):
        """
        Adding a Selafin file to the class

        @param file_name (string) Name of the Serafin file
        """
        slf = SELAFIN(file_name)
        if self.slf == None:
            self.slf = slf
        self.slfs.append(slf)
        self.suite = self.isSuite()
        self.merge = self.isMerge()

    def isSuite(self):
        """
        Returns true if all the files have the same variables as the first one

        @return (boolean) value of the test
        """
        same = True
        for slf in self.slfs[1:]:
            for var in slf.VARNAMES:
                same = same and (var in self.slfs[0].VARNAMES)
            for var in slf.CLDNAMES:
                same = same and (var in self.slfs[0].CLDNAMES)
        return same

    def isMerge(self):
        """
        Returns true if all the files have the same time steps

        @return (boolean) value of the test
        """
        same = True
        for slf in self.slfs[1:]:
            mmax = 1.e-5 + np.max(slf.tags['times']) +\
                     np.max(self.slfs[0].tags['times'])
            #/!\ max always positive
            accuracy = np.power(10.0, -5+np.floor(np.log10(mmax)))
            if len(slf.tags['times']) != len(self.slfs[0].tags['times']):
                same = False
            else:
                for time1, time2 in zip(slf.tags['times'],
                                        self.slfs[0].tags['times']):
                    same = same and (accuracy > (time1-time2))
        return same

    def pop(self, index=0):
        """
        Returns and remove a file from the list of files.
        If the index is given the file at that index is taken.

        @param index (int) index of the file to take (default=0)

        @return (SELAFIN) A selafin object
        """
        index = max(0, min(index, len(self.slfs)-1))
        return self.slfs.pop(self.slfs[index])

    # TODO: files also have to have the same header
    def putContent(self, file_name):
        """
        Write the merge/suite of all the files contained in the class into a
        single file

        @param file_name (string) Name of the output file
        """
        if self.suite and self.merge:
            if len(self.slfs) == 2:  # /!\ difference only between two files
                self.slf.fole.update({'hook': open(file_name, 'wb')})
                self.slf.fole['name'] = file_name
                ibar = 0
                pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
                self.slf.appendHeaderSLF()
                for itime in range(len(self.slf.tags['times'])):
                    ibar += 1
                    self.slf.appendCoreTimeSLF(itime)
                    self.slf.appendCoreVarsSLF(self.slf.getVALUES(itime)\
                                               -self.slfs[1].getVALUES(itime))
                    pbar.update(ibar)
                pbar.finish()
            else:
                self.slf.putContent(file_name) # just a copy
        elif self.suite:
            self.slf.fole.update({'hook': open(file_name, 'wb')})
            self.slf.fole['name'] = file_name
            ibar = 0
            pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
            self.slf.appendHeaderSLF()
            for itime in range(len(self.slf.tags['times'])):
                ibar += 1
                time = self.slf.tags['times'][itime]
                self.slf.appendCoreTimeSLF(itime)
                self.slf.appendCoreVarsSLF(self.slf.getVALUES(itime))
                pbar.update(ibar)
            pbar.finish()
            for slf in self.slfs:
                slf.fole = self.slf.fole
                ibar = 0
                pbar = ProgressBar(maxval=len(slf.tags['times'])).start()
                for itime in range(len(slf.tags['times'])):
                    if slf.tags['times'][itime] > time:
                        ibar += 1
                        time = slf.tags['times'][itime]
                        slf.appendCoreTimeSLF(itime)
                        slf.appendCoreVarsSLF(slf.getVALUES(itime))
                        pbar.update(ibar)
                pbar.finish()
            self.slf.fole['hook'].close()
        elif self.merge:
            self.slf.fole.update({'hook':open(file_name, 'wb')})
            self.slf.fole['name'] = file_name
            for slf in self.slfs[1:]:
                slf.fole = self.slf.fole
                idvars = []
                for var in range(len(slf.VARNAMES)):
                    if var not in self.slf.VARNAMES:
                        idvars.append(var)
                        self.slf.VARNAMES.append(slf.VARNAMES[var])
                        self.slf.VARUNITS.append(slf.VARUNITS[var])
                for var in range(len(slf.CLDNAMES)):
                    if var not in self.slf.CLDNAMES:
                        idvars.append(var+slf.NBV1)
                        self.slf.CLDNAMES.append(slf.CLDNAMES[var])
                        self.slf.CLDUNITS.append(slf.CLDUNITS[var])
                slf.VARINDEX = idvars
                self.slf.NBV1 = len(self.slf.VARNAMES)
                self.slf.NBV2 = len(self.slf.CLDNAMES)
            ibar = 0
            pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
            self.slf.appendHeaderSLF()
            for itime in range(len(self.slf.tags['times'])):
                ibar += 1
                self.slf.appendCoreTimeSLF(itime)
                self.slf.appendCoreVarsSLF(self.slf.getVALUES(itime))
                for slf in self.slfs[1:]:
                    self.slf.appendCoreVarsSLF(slf.getVALUES(itime))
                pbar.update(ibar)
            pbar.finish()
            self.slf.fole['hook'].close()
        elif len(self.slf.tags['times']) == 1 and len(self.slfs) == 2:
        # self.slf will be distributed over the time frames of the scond other
            self.slf.fole.update({'hook':open(file_name, 'wb')})
            self.slf.fole['name'] = file_name
            slf = self.slfs[1]
            slf.fole = self.slf.fole
            idvars = []
            for var in range(len(slf.VARNAMES)):
                if var not in self.slf.VARNAMES:
                    idvars.append(var)
                    self.slf.VARNAMES.append(slf.VARNAMES[var])
                    self.slf.VARUNITS.append(slf.VARUNITS[var])
            for var in range(len(slf.CLDNAMES)):
                if var not in self.slf.CLDNAMES:
                    idvars.append(var+slf.NBV1)
                    self.slf.CLDNAMES.append(slf.CLDNAMES[var])
                    self.slf.CLDUNITS.append(slf.CLDUNITS[var])
            slf.VARINDEX = idvars
            self.slf.NBV1 = len(self.slf.VARNAMES)
            self.slf.NBV2 = len(self.slf.CLDNAMES)
            ibar = 0
            pbar = ProgressBar(maxval=len(slf.tags['times'])).start()
            self.slf.appendHeaderSLF()
            for itime in range(len(slf.tags['times'])):
                ibar += 1
                slf.appendCoreTimeSLF(slf, itime)
                self.slf.appendCoreVarsSLF(self.slf.getVALUES(0))
                slf.appendCoreVarsSLF(slf.getVALUES(itime))
                pbar.update(ibar)
            pbar.finish()
            self.slf.fole['hook'].close()
        else:
            raise Exception("Does not know how to merge your files. Try either:\n"
                            "    + to make sure your files have the same time support"
                            "    + to make sure your files have the same variables")

    def __del__(self):
        """
        Deleting the object
        """
        if self.slf != None:
            del self.slf
        if self.slfs != []:
            for slf in self.slfs:
                del slf
