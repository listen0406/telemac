from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
from struct import unpack, pack
import numpy as np
from formats.parserSELAFIN import getEndianFromChar, getFloatTypeFromFloat
from utils.progressbar import ProgressBar
from scipy.spatial import cKDTree
from matplotlib.tri import Triangulation

class SELAFIN(object):
    """                                 (DOXYGEN parsing)
    Class Selafin

    @brief
        Read and create Selafin files with python

    @details
        The idea is to be able to set floatType and floatTypeSize from
        outside when we start to write a selafinfiles.
        This will make it possible to do some kind of converters

    @history
        - switch between big/little endian
        - switch to double precission only for float

    @TODO
        - changes where only tested for simple reading, writing must still be
          done
        - getSERIES was not tested
        - all appen and put functions must be tested
        - needs some intensive testing
    """

    DATETIME = np.asarray([1972, 7, 13, 17, 24, 27])
    # ... needed here because optional in SLF (static)

    def __init__(self, fileName):
        """
        Intialisation of the class

        @param fileName (string) Name of the file
        """
        self.file = {}
        self.file.update({'name': fileName})
        # "<" means little-endian, ">" means big-endian
        self.file.update({'endian': ">"})
        self.file.update({'float': ('f', 4)}) #'f' size 4, 'd' = size 8
        if fileName != '':
            self.file.update({'hook':open(fileName, 'rb')})
            # ~~> checks endian encoding
            self.file['endian'] = getEndianFromChar(self.file['hook'], 80)
            # ~~> header parameters
            self.tags = {'meta': self.file['hook'].tell()} #TODO remove?
            self.getHeaderMetaDataSLF()
            # ~~> sizes and connectivity
            self.getHeaderIntegersSLF()
            # ~~> checks float encoding
            self.file['float'] = getFloatTypeFromFloat(\
                      self.file['hook'], self.file['endian'], self.NPOIN3)
            # ~~> xy mesh
            self.getHeaderFloatsSLF()
            # ~~> time series
            self.tags = {'cores':[], 'times':[]}
            self.getTimeHistorySLF()
        else:
            self.TITLE = ''
            self.NBV1 = 0
            self.NBV2 = 0
            self.NVAR = self.NBV1 + self.NBV2
            self.VARINDEX = range(self.NVAR)
            self.IPARAM = []
            self.NELEM3 = 0
            self.NPOIN3 = 0
            self.NDP3 = 0
            self.NPLAN = 1
            self.NELEM2 = 0
            self.NPOIN2 = 0
            self.NDP2 = 0
            self.NBV1 = 0
            self.VARNAMES = []
            self.VARUNITS = []
            self.NBV2 = 0
            self.CLDNAMES = []
            self.CLDUNITS = []
            self.IKLE3 = []
            self.IKLE2 = []
            self.IPOB2 = []
            self.IPOB3 = []
            self.MESHX = []
            self.MESHY = []
            self.tags = {'cores':[], 'times':[]}
        self.fole = {}
        self.fole.update({'name': ''})
        self.fole.update({'endian':self.file['endian']})
        self.fole.update({'float':self.file['float']})
        self.tree = None
        self.neighbours = None
        self.edges = None
        self.alterZnames = []

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #   Parsing the Big- and Little-Endian binary file
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    def getHeaderMetaDataSLF(self):
        """
        Reads title, variable names and units, date and time
        """
        f = self.file['hook']
        endian = self.file['endian']
        # ~~ Read title ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        _, tmp, _ = unpack(endian+'i80si', f.read(4+80+4))
        self.TITLE = tmp.decode('utf-8')
        # ~~ Read NBV(1) and NBV(2) ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        _, self.NBV1, self.NBV2, _ = unpack(endian+'iiii', f.read(4+8+4))
        self.NVAR = self.NBV1 + self.NBV2
        self.VARINDEX = range(self.NVAR)
        # ~~ Read variable names and units ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        self.VARNAMES = []
        self.VARUNITS = []
        for _ in range(self.NBV1):
            _, vn, vu, _ = unpack(endian+'i16s16si', f.read(4+16+16+4))
            self.VARNAMES.append(vn.decode('utf8'))
            self.VARUNITS.append(vu.decode('utf8'))
        self.CLDNAMES = []
        self.CLDUNITS = []
        for _ in range(self.NBV2):
            _, vn, vu, _ = unpack(endian+'i16s16si', f.read(4+16+16+4))
            self.CLDNAMES.append(vn.decode('utf8'))
            self.CLDUNITS.append(vu.decode('utf8'))
        # ~~ Read IPARAM array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        d = unpack(endian+'12i', f.read(4+40+4))
        self.IPARAM = np.asarray(d[1:11])
        # ~~ Read DATE/TIME array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        self.DATETIME = np.asarray([1972, 7, 13, 17, 15, 13])
        if self.IPARAM[9] == 1:
            d = unpack(endian+'8i', f.read(4+24+4))
            self.DATETIME = np.asarray(d[1:9])

    def getHeaderIntegersSLF(self):
        """
        Reads nelem, npoin, ndp, nplan, ikle and ipobo
        """
        f = self.file['hook']
        endian = self.file['endian']
        # ~~ Read NELEM3, NPOIN3, NDP3, NPLAN ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        _, self.NELEM3, self.NPOIN3, self.NDP3, self.NPLAN, _ = \
                  unpack(endian+'6i', f.read(4+16+4))
        self.NELEM2 = self.NELEM3
        self.NPOIN2 = self.NPOIN3
        self.NDP2 = self.NDP3
        self.NPLAN = max(1, self.NPLAN)
        if self.IPARAM[6] > 1:
            self.NPLAN = self.IPARAM[6] # /!\ How strange is that ?
            self.NELEM2 = self.NELEM3 // (self.NPLAN - 1)
            self.NPOIN2 = self.NPOIN3 // self.NPLAN
            self.NDP2 = self.NDP3 // 2
        # ~~ Read the IKLE array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.seek(4, 1)
        self.IKLE3 = np.array(unpack(endian+str(self.NELEM3*self.NDP3)+'I',
                                     f.read(4*self.NELEM3*self.NDP3))) - 1
        f.seek(4, 1)
        self.IKLE3 = self.IKLE3.reshape((self.NELEM3, self.NDP3))
        if self.NPLAN > 1:
            self.IKLE2 = np.compress(np.repeat([True, False], self.NDP2),
                                     self.IKLE3[0:self.NELEM2], axis=1)
        else:
            self.IKLE2 = self.IKLE3
        # ~~ Read the IPOBO array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.seek(4, 1)
        self.IPOB3 = np.asarray(unpack(endian+str(self.NPOIN3)+'i',
                                       f.read(4*self.NPOIN3)))
        f.seek(4, 1)
        self.IPOB2 = self.IPOB3[0:self.NPOIN2]

    def getHeaderFloatsSLF(self):
        """
        Reads the mesh coordinates
        """
        f = self.file['hook']
        endian = self.file['endian']
        # ~~ Read the x-coordinates of the nodes ~~~~~~~~~~~~~~~~~~
        ftype, fsize = self.file['float']
        f.seek(4, 1)
        self.MESHX = np.asarray(unpack(endian+str(self.NPOIN3)+ftype,
                                       f.read(fsize*self.NPOIN3))[0:self.NPOIN2])
        f.seek(4, 1)
        # ~~ Read the y-coordinates of the nodes ~~~~~~~~~~~~~~~~~~
        f.seek(4, 1)
        self.MESHY = np.asarray(unpack(endian+str(self.NPOIN3)+ftype,
                                       f.read(fsize*self.NPOIN3))[0:self.NPOIN2])
        f.seek(4, 1)

    def getTimeHistorySLF(self):
        """
        Reads all result values
        """
        f = self.file['hook']
        endian = self.file['endian']
        ftype, fsize = self.file['float']
        ATs = []
        ATt = []
        while True:
            try:
                ATt.append(f.tell())
                # ~~ Read AT ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                f.seek(4, 1)
                ATs.append(unpack(endian+ftype, f.read(fsize))[0])
                f.seek(4, 1)
                # ~~ Skip Values ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                f.seek(self.NVAR*(4+fsize*self.NPOIN3+4), 1)
            except:
                ATt.pop(len(ATt)-1)   # since the last record failed the try
                break
        self.tags.update({'cores': ATt})
        self.tags.update({'times': np.asarray(ATs)})

    def getVariablesAt(self, frame, varsIndexes):
        """
        Get values for a given time step and a list of variables

        @param frame (int) Time step to extract
        @param varsIndexes (list) List of variable names

        @return (np.array) array containg the values for each variable
        """
        f = self.file['hook']
        endian = self.file['endian']
        ftype, fsize = self.file['float']
        if fsize == 4:
            z = np.zeros((len(varsIndexes), self.NPOIN3), dtype=np.float32)
        else:
            z = np.zeros((len(varsIndexes), self.NPOIN3), dtype=np.float64)
        # if tags has 31 frames, len(tags)=31 from 0 to 30,
        # then frame should be >= 0 and < len(tags)
        if frame < len(self.tags['cores']) and frame >= 0:
            f.seek(self.tags['cores'][frame])
            f.seek(4+fsize+4, 1)
            for ivar in range(self.NVAR):
                f.seek(4, 1)
                if ivar in varsIndexes:
                    z[varsIndexes.index(ivar)] = \
                              unpack(endian+str(self.NPOIN3)+ftype,
                                     f.read(fsize*self.NPOIN3))
                else:
                    f.seek(fsize*self.NPOIN3, 1)
                f.seek(4, 1)
        return z

    def alterEndian(self):
        """
        Alter Endian for the file
        """
        if self.fole['endian'] == ">":
            self.fole['endian'] = "<"
        else:
            self.fole['endian'] = ">"

    def alterFloat(self):
        """
        Alter the precision for float
        """
        if self.fole['float'] == ('f', 4):
            self.fole['float'] = ('d', 8)
        else:
            self.fole['float'] = ('f', 4)

    def alterVALUES(self, vars=None, mZ=1, pZ=0):
        """
        Set alter values
        """
        if vars != None:
            self.alterZm = mZ
            self.alterZp = pZ
            self.alterZnames = vars.split(':')

    def appendHeaderSLF(self):
        """
        Write the header part of the file
        """
        f = self.fole['hook']
        endian = self.fole['endian']
        ftype, fsize = self.fole['float']
        # ~~ Write title ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'i80si', 80, self.TITLE.encode('utf8'), 80))
      # ~~ Write NBV(1) and NBV(2) ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'iiii', 4+4, self.NBV1, self.NBV2, 4+4))
        # ~~ Write variable names and units ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        for i in range(self.NBV1):
            f.write(pack(endian+'i', 32))
            f.write(pack(endian+'16s', self.VARNAMES[i].encode('utf8')))
            f.write(pack(endian+'16s', self.VARUNITS[i].encode('utf8')))
            f.write(pack(endian+'i', 32))
        for i in range(self.NBV2):
            f.write(pack(endian+'i', 32))
            f.write(pack(endian+'16s', self.CLDNAMES[i]))
            f.write(pack(endian+'16s', self.CLDUNITS[i]))
            f.write(pack(endian+'i', 32))
        # ~~ Write IPARAM array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'i', 4*10))
        for i in range(len(self.IPARAM)):
            f.write(pack(endian+'i', self.IPARAM[i]))
        f.write(pack(endian+'i', 4*10))
        # ~~ Write DATE/TIME array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if self.IPARAM[9] == 1:
            f.write(pack(endian+'i', 4*6))
            for i in range(6):
                f.write(pack(endian+'i', self.DATETIME[i]))
            f.write(pack(endian+'i', 4*6))
        # ~~ Write NELEM3, NPOIN3, NDP3, NPLAN ~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'6i', 4*4, self.NELEM3, self.NPOIN3,
                     self.NDP3, 1, 4*4))
        # ~~ Write the IKLE array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'I', 4*self.NELEM3*self.NDP3))
        f.write(pack(endian+str(self.NELEM3*self.NDP3)+'I',
                     *(self.IKLE3.ravel()+1)))
        f.write(pack(endian+'I', 4*self.NELEM3*self.NDP3))
        # ~~ Write the IPOBO array ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'i', 4*self.NPOIN3))
        f.write(pack(endian+str(self.NPOIN3)+'i', *(self.IPOB3)))
        f.write(pack(endian+'i', 4*self.NPOIN3))
        # ~~ Write the x-coordinates of the nodes ~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'i', fsize*self.NPOIN3))
        for i in range(self.NPLAN):
            f.write(pack(endian+str(self.NPOIN2)+ftype, *(self.MESHX)))
        f.write(pack(endian+'i', fsize*self.NPOIN3))
        # ~~ Write the y-coordinates of the nodes ~~~~~~~~~~~~~~~~~~~~~~~
        f.write(pack(endian+'i', fsize*self.NPOIN3))
        for i in range(self.NPLAN):
            f.write(pack(endian+str(self.NPOIN2)+ftype, *(self.MESHY)))
        f.write(pack(endian+'i', fsize*self.NPOIN3))

    def appendCoreTimeSLF(self, t):
        """
        Write time value

        @param t (float) Time value
        """
        f = self.fole['hook']
        endian = self.fole['endian']
        ftype, fsize = self.fole['float']
        # Print time record
        if type(t) == type(0.0):
            f.write(pack(endian+'i'+ftype+'i', fsize, t, fsize))
        else:
            f.write(pack(endian+'i'+ftype+'i', fsize, self.tags['times'][t],
                         fsize))

    def appendCoreVarsSLF(self, VARSOR):
        """
        Write variable informations

        @param VARSOR (list) List of value for each variable
        """
        f = self.fole['hook']
        endian = self.fole['endian']
        ftype, fsize = self.fole['float']
        # Print variable records
        for var in VARSOR:
            f.write(pack(endian+'i', fsize*self.NPOIN3))
            f.write(pack(endian+str(self.NPOIN3)+ftype, *(var)))
            f.write(pack(endian+'i', fsize*self.NPOIN3))

    def putContent(self, fileName, showbar=True):
        """
        Write content of the object into a Serafin file

        @param fileName (string) Name of the serafin file
        @param showbar (boolean) If True displays a showbar
        """
        self.fole.update({'name': fileName})
        self.fole.update({'hook': open(fileName, 'wb')})
        ibar = 0
        if showbar:
            pbar = ProgressBar(maxval=len(self.tags['times'])).start()
        self.appendHeaderSLF()
        for time in range(len(self.tags['times'])):
            ibar += 1
            self.appendCoreTimeSLF(time)
            self.appendCoreVarsSLF(self.getVALUES(time))
            if showbar:
                pbar.update(ibar)
        self.fole['hook'].close()
        if showbar:
            pbar.finish()

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #   Tool Box
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    def getVALUES(self, t):
        """
        Get values for all variables for a give time step
        If alterVales were set it applies modification
        """
        varsor = self.getVariablesAt(t, self.VARINDEX)
        for alter_var in self.alterZnames:
            for var in range(len(self.VARNAMES)):
                if alter_var.lower() in self.VARNAMES[var].lower():
                    varsor[var] = self.alterZm * varsor[var] + self.alterZp
            for var in range(len(self.CLDNAMES)):
                if alter_var.lower() in self.CLDNAMES[var].lower():
                    varsor[var+self.NBV1] = \
                            self.alterZm * varsor[var+self.NBV1]+ self.alterZp
        return varsor

    def getSERIES(self, nodes, varsIndexes=[], showbar=True):
        """
        Return the value for a list of nodes on variables given in varsIndexes
        for each time step

        @param nodes (list) list of nodes for which to extract data
        @param varsIndexes (list) List of variables to extract data for
        @param showbar (boolean) If True display a showbar for the progress

        """
        f = self.file['hook']
        endian = self.file['endian']
        ftype, fsize = self.file['float']
        if varsIndexes == []:
            varsIndexes = self.VARINDEX
        # ~~ Ordering the nodes ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # This assumes that nodes starts at 1
        onodes = np.sort(np.array(zip(range(len(nodes)), nodes),
                                  dtype=[('0', int), ('1', int)]),
                         order='1')
        # ~~ Extract time profiles ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if fsize == 4:
            z = np.zeros((len(varsIndexes), len(nodes),
                          len(self.tags['cores'])),
                         dtype=np.float32)
        else:
            z = np.zeros((len(varsIndexes), len(nodes),
                          len(self.tags['cores'])),
                         dtype=np.float64)
        f.seek(self.tags['cores'][0])
        if showbar:
            pbar = ProgressBar(maxval=len(self.tags['cores'])).start()
        for time in range(len(self.tags['cores'])):
            f.seek(self.tags['cores'][time])
            f.seek(4+fsize+4, 1)
            if showbar:
                pbar.update(time)
            for ivar in range(self.NVAR):
                f.seek(4, 1)
                if ivar in varsIndexes:
                    jnod = onodes[0]
                    f.seek(fsize*(jnod[1]-1), 1)
                    z[varsIndexes.index(ivar), jnod[0], time] = \
                              unpack(endian+ftype, f.read(fsize))[0]
                    for inod in onodes[1:]:
                        f.seek(fsize*(inod[1]-jnod[1]-1), 1)
                        z[varsIndexes.index(ivar), inod[0], time] = \
                                  unpack(endian+ftype, f.read(fsize))[0]
                        jnod = inod
                    f.seek(fsize*self.NPOIN3-fsize*jnod[1], 1)
                else:
                    f.seek(fsize*self.NPOIN3, 1)
                f.seek(4, 1)
        if showbar:
            pbar.finish()
        return z

    def setKDTree(self, set=False):
        """
        Builds a KDTree (impoves search of neighbors)

        @param set (boolean) Force reset of tree
        """
        if set or self.tree == None:
            isoxy = np.column_stack((np.sum(self.MESHX[self.IKLE2],
                                            axis=1)/3.0,
                                     np.sum(self.MESHY[self.IKLE2],
                                            axis=1)/3.0))
            self.tree = cKDTree(isoxy)

    def setMPLTri(self, set=False):
        """
        Build neighbours from matplotlib

        @param set (boolean) Force computing neighbours
        """
        if set or self.neighbours == None or self.edges == None:
            #from matplotlib.tri import Triangulation
            mpltri = Triangulation(self.MESHX, self.MESHY, self.IKLE2)\
                        .get_cpp_triangulation()
            self.neighbours = mpltri.get_neighbors()
            self.edges = mpltri.get_edges()

    def __del__(self):
        """
        Deleting the object
        """
        if self.file['name'] != '':
            self.file['hook'].close()

