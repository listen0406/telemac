"""
Contains the class PARAFINS
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
from os import path, getcwd
import sys
import numpy as np
import glob
from copy import deepcopy
# ~~> dependencies towards other pytel/modules
from formats.SELAFINS import SELAFINS
from formats.SELAFIN import SELAFIN
from utils.progressbar import ProgressBar

class PARAFINS(SELAFINS):
    """
    Class to handle partitionned serafin files
    """

    def __init__(self, fileName, root=None):
        """
        Initialise the class

        @param fileName (string) Name of the global selafin file
        @param root (string) Name of the non partitionned file

        """
        SELAFINS.__init__(self)
        # ~~> The main slf is based on the header of the GEO file
        self.slf = SELAFIN(fileName)
        self.file = self.slf.file
        self.fole = self.slf.fole
        if root != None:
            # ~~> Loading the individual headers
            self.addRoot(root)
            # ~~> Making sure there are all inter-compatible
            if self.suite and self.merge:
                self.slf.tags = self.slfs[0].tags
                self.slf.NBV1 = self.slfs[0].NBV1
                self.slf.VARNAMES = self.slfs[0].VARNAMES
                self.slf.VARUNITS = self.slfs[0].VARUNITS
                self.slf.NBV2 = self.slfs[0].NBV2
                self.slf.CLDNAMES = self.slfs[0].CLDNAMES
                self.slf.CLDUNITS = self.slfs[0].CLDUNITS
                self.slf.NVAR = self.slf.NBV1 + self.slf.NBV2
                self.slf.VARINDEX = range(self.slf.NVAR)
            else:
                raise Exception("... Incompatibilities between files "
                                "for {}".format( path.basename(root)))

            # ~~> Create the corresponding map
            self.mapPOIN = np.zeros(self.slf.NPOIN3, dtype=np.int)
            for i, slf in zip(range(len(self.slfs)), self.slfs):
                self.mapPOIN[slf.IPOB3-1] = i

    def alterEndian(self):
        """
        Alter Endianess
        """
        self.slf.alterEndian()

    def alterFloat(self):
        """
        Alter float precision
        """
        self.slf.alterFloat()

    def addRoot(self, root):
        """
        Add a list of partitioned files

        @param root (string) Name of the non partitionned file
        """
        # ~~> list all entries
        diroot = path.dirname(root)
        if path.dirname(root).strip() == '':
            diroot = getcwd()
        root = path.join(diroot, path.basename(root))
        slfnames = glob.glob(root+'?????-?????')
        # ~~> match expression
        if slfnames == []:
            print("... Could not find any sub-files to the root: "+root)
            return []
        npsize = len(slfnames)
        for nptime in range(npsize):
            fle = root+'{0:05d}-{1:05d}'.format(npsize-1, nptime)
            if not fle in slfnames:
                print("... Could not find the following sub-file in "\
                      "the list: "+fle)
                return []
        print('      +> Reading the header from the following partitions:')
        for fle in sorted(slfnames):
            print('         ~> '+path.basename(fle))
            slf = SELAFIN(fle)
            self.slfs.append(slf)
        return

    def getPALUES(self, t):
        """
        get values for a given time step on the global mesh

        @param t (int) Time step

        @return (np.array) Containing value for each variable
        """
        _, fsize = self.file['float']
        if len(self.slfs) > 0:
            if fsize == 4:
                VARSOR = np.zeros((self.slf.NBV1+self.slf.NBV2,
                                   self.slf.NPOIN3),
                                  dtype=np.float32)
            else:
                VARSOR = np.zeros((self.slf.NBV1+self.slf.NBV2,
                                   self.slf.NPOIN3),
                                  dtype=np.float64)
            for slf in self.slfs:
                VARSUB = slf.getVALUES(t)
                for v in range(self.slf.NVAR):
                    VARSOR[v][slf.IPOB3-1] = VARSUB[v]
        else:
            VARSOR = self.slf.getVALUES(t)
        return VARSOR

    def getSERIES(self, nodes, varsIndexes=[]):
        """
        get series (value on a point for all time step) for the global mesh

        @param nodes (list) List of nodes to extract series for
        @param varsIndexes (list) List of variables for which to extract data

        @return (np.array) containing the series
        """
        _, fsize = self.file['float']
        if varsIndexes == []:
            varsIndexes = self.slf.VARINDEX
        if len(self.slfs) > 0:
            if fsize == 4:
                z = np.zeros((len(varsIndexes), len(nodes),
                                  len(self.slf.tags['cores'])),
                                 dtype=np.float32)
            else:
                z = np.zeros((len(varsIndexes), len(nodes),
                                  len(self.slf.tags['cores'])),
                                 dtype=np.float64)
            mproc = self.mapPOIN[nodes]
            print('      +> Extracting time series from the following'\
                  ' partitions:')
            for islf, slf in zip(range(len(self.slfs)), self.slfs):
                if not islf in mproc:
                    continue
                # ~~> Filter the list of nodes according to sub IPOBO
                subGnodes = np.compress(mproc == islf,
                                        np.array(list(zip(range(len(nodes)),
                                                          nodes)),
                                                 dtype=[('r', int),
                                                        ('n', int)]))
                # /!\ why does this work in a sorted way ?
                subLnodes = np.searchsorted(np.sort(slf.IPOB2),
                                            subGnodes['n']) + 1
                print('         ~> '+str(len(subLnodes))+\
                        ' nodes from partition '+str(islf))
                # ~~> Get the series from individual sub-files
                subz = slf.getSERIES(subLnodes, varsIndexes)
                # ~~> Reorder according to original list of nodes
                for v in range(len(varsIndexes)):
                    z[v][subGnodes['r']] = subz[v]
            return z
        else: return self.slf.getSERIES(nodes)  # ,varsIndexes not necessary

    # TODO: files also have to have the same header
    def putContent(self, fileName, showbar=True):
        """
        Write global content into fileName

        @param fileName (string) Name of the output file
        @param showbar (boolean) display a showbar (default=True)
        """
        self.slf.fole.update({'hook':open(fileName, 'wb')})
        ibar = 0
        if showbar:
            pbar = ProgressBar(maxval=len(self.slf.tags['times'])).start()
        self.slf.appendHeaderSLF()
        # ~~> Time stepping
        for itime in range(len(self.slf.tags['times'])):
            ibar += 1
            self.slf.appendCoreTimeSLF(itime) # Time stamps
            self.slf.appendCoreVarsSLF(self.getPALUES(itime))
            if showbar:
                pbar.update(ibar)
        self.slf.fole['hook'].close()
        if showbar:
            pbar.finish()

    def cutContent(self, root, showbar=True):
        """
        Apply existing partition to other files

        @param root (string) Name of the global geometry file
        @param showbar (bolean) to display the showbar
        """
        islf = SELAFIN(root)
        print('      +> Writing the core of the following partitions:')
        #TODO: do this loop in python parallel with a
        # bottle neck at islf.getVALUES(t)
        for slf in self.slfs:
            sub = deepcopy(slf)
            sub.fole.update({'endian':islf.fole['endian']})
            sub.fole.update({'float':islf.fole['float']})
            _, fsize = islf.fole['float']
            # ~~ Conversion to local islf ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # you know the geom is 2D
            # keep the IPOBO2, X2D, Y2D and IKLE2 and replace the rest
            sub.NPLAN = islf.NPLAN
            sub.IPARAM = islf.IPARAM

            # ~~> matching partitions
            if self.slf.NPOIN2 == islf.NPOIN2:
                sub.NDP2 = islf.NDP2
                sub.NDP3 = islf.NDP3
                sub.NPOIN3 = sub.NPOIN2*islf.NPLAN
                if islf.NPLAN > 1:
                    sub.NELEM3 = sub.NELEM2*(islf.NPLAN-1)
                    tmp = np.repeat(sub.IPOB2, islf.NPLAN)\
                            .reshape((sub.NPOIN2, islf.NPLAN))
                    sub.IPOB3 = np.ravel(np.add(tmp, \
                            sub.NPOIN2*np.arange(islf.NPLAN)).T)
                    sub.IKLE3 = \
                        np.repeat(sub.NPOIN2*np.arange(islf.NPLAN-1),
                                  sub.NELEM2*islf.NDP3)\
                          .reshape((sub.NELEM2*(islf.NPLAN-1), islf.NDP3)) + \
                        np.tile(np.add(np.tile(sub.IKLE2, 2),
                                       np.repeat(sub.NPOIN2*np.arange(2),
                                                 sub.NDP2)),
                                (islf.NPLAN-1, 1))
                else:
                    sub.NELEM3 = sub.NELEM2
                    sub.IPOB3 = sub.IPOB2
                    sub.IKLE3 = sub.IKLE2
                indices = sub.IPOB2-1

            # ~~> filtered partitions / non reversable !
            else:
                # Intersection with the local domain (sub of slfs):
                # the intersection could be empty
                intsect = np.in1d(islf.IPOB2, np.sort(sub.IPOB2))
                # The new compressed IPOBO
                sub.IPOB2 = np.compress(intsect, islf.IPOB2)
                # Those node numbers of the islf you keep ~> converting
                # True/False into indices
                indices = np.arange(len(islf.IPOB2), dtype=np.int)[intsect]
                # Set the array that only includes elements of islf.IKLE2
                # with at least two nodes in the subdomain
                ikles2_1d = np.in1d(islf.IKLE2, np.sort(indices))\
                              .reshape(islf.NELEM2, islf.NDP2)
                GKLE2 = islf.IKLE2[np.where(np.sum(ikles2_1d, axis=1) == \
                                              islf.NDP2)]
                # re-numbering IKLE2 as a local connectivity matrix
                KNOLG = np.unique(np.ravel(GKLE2))
                KNOGL = dict(zip(KNOLG, range(len(KNOLG))))
                sub.IKLE2 = - np.ones_like(GKLE2, dtype=np.int)
                for k in range(len(GKLE2)):
                    for ki in range(islf.NDP2):
                        # /!\ sub.IKLE2 has a local numbering,
                        # fit to the boundary elements
                        sub.IKLE2[k][ki] = KNOGL[GKLE2[k][ki]]
                # Set the remaining integers
                sub.NPOIN2 = len(sub.IPOB2)
                sub.NELEM2 = len(sub.IKLE2)
                sub.NDP2 = islf.NDP2
                sub.NDP3 = islf.NDP3
                sub.NPOIN3 = sub.NPOIN2*islf.NPLAN
                if islf.NPLAN > 1:
                    sub.NELEM3 = sub.NELEM2*(islf.NPLAN-1)
                    tmp = np.repeat(sub.IPOB2, islf.NPLAN)\
                            .reshape((sub.NPOIN2, islf.NPLAN))
                    sub.IPOB3 = np.ravel(np.add(tmp,\
                                   sub.NPOIN2*np.arange(islf.NPLAN)).T)
                    sub.IKLE3 = \
                        np.repeat(sub.NPOIN2*np.arange(islf.NPLAN-1),
                                  sub.NELEM2*islf.NDP3)\
                          .reshape((sub.NELEM2*(islf.NPLAN-1), islf.NDP3)) + \
                        np.tile(np.add(np.tile(sub.IKLE2, 2),
                                       np.repeat(sub.NPOIN2*np.arange(2),
                                                 sub.NDP2)),
                                (islf.NPLAN-1, 1))
                else:
                    sub.NELEM3 = sub.NELEM2
                    sub.IPOB3 = sub.IPOB2
                    sub.IKLE3 = sub.IKLE2
                # Set the remaining floats
                sub.MESHX = islf.MESHX[indices]
                sub.MESHY = islf.MESHY[indices]

            # ~~ Addition of variables from islf ~~~~~~~~~~~~~~~~~~~~~~
            sub.TITLE = islf.TITLE
            sub.DATETIME = islf.DATETIME
            sub.VARNAMES = islf.VARNAMES
            sub.VARUNITS = islf.VARUNITS
            sub.CLDNAMES = islf.CLDNAMES
            sub.CLDUNITS = islf.CLDUNITS
            sub.NBV1 = islf.NBV1
            sub.NBV2 = islf.NBV2
            sub.NVAR = sub.NBV1+sub.NBV2
            # ~~ putContent ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            fileName = path.basename(sub.file['name'])\
                           .replace(self.slf.file['name'], root)
            sub.fole.update({'hook':open(fileName, 'wb')})
            sub.appendHeaderSLF()
            print('         ~> '+path.basename(fileName))
            # ~~> Time stepping
            sub.tags['times'] = islf.tags['times']
            if fsize == 4:
                VARSORS = np.zeros((sub.NVAR, sub.NPOIN3), dtype=np.float32)
            else:
                VARSORS = np.zeros((sub.NVAR, sub.NPOIN3), dtype=np.float64)
            for itime in range(len(islf.tags['times'])):
                sub.appendCoreTimeSLF(itime) # Time stamps
                for ivar, var in zip(range(sub.NVAR), islf.getVALUES(itime)):
                    for n in range(sub.NPLAN):
                        VARSORS[ivar][n*sub.NPOIN2:(n+1)*sub.NPOIN2] = \
                              var[n*islf.NPOIN2:(n+1)*islf.NPOIN2][indices]
                sub.appendCoreVarsSLF(VARSORS)
            sub.fole['hook'].close()

