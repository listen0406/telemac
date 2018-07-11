"""
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
import numpy as np
from datetime import datetime, timedelta
import math
# ~~> dependencies towards other modules
from formats.SELAFIN import SELAFIN
from utils.progressbar import ProgressBar
#
try:
    import pygrib
    importgrib = True
except:
    importgrib = False

class Grib(object):

    def __init__(self, dataset, request, stream):

        self.request = request
        # ~~> inheritence
        self.slf2d = SELAFIN('')
        self.slf2d.TITLE = ''
        self.slf2d.fole = {}
        self.dataset = []
        self.variables = []

        print('   +> identifying relevant files, by variables')
        # ~~> filter requested variables
        self.variables = []
        foundDataset = []
        ibar = 0
        pbar = ProgressBar(maxval=len(dataset)).start()
        for d in dataset:
            grbs = pygrib.open(d)
            for grb in grbs:
                if str(grb.indicatorOfParameter) in request['param'].split('/'):
                    if d not in foundDataset:
                        foundDataset.append(d)
                    if grb.indicatorOfParameter not in self.variables:
                        self.variables.append(grb.indicatorOfParameter)
                    else: break
            grbs.close()
            ibar += 1
            pbar.update(ibar)
        pbar.finish()
        if self.variables == []:
            raise Exception('... could not find the requested valiables.\n\n')

        print('   +> sorting out timeline')
        # ~~>  checking consistency of origin of date and time
        for d in foundDataset:
            grbs = pygrib.open(d)
            for grb in grbs:
                AT0 = pygrib.julian_to_datetime(grb.julianDay)
                break
            break
        print('      - start date and time', AT0)
        self.slf2d.DATETIME = [d for d in AT0.timetuple()[0:6]]
        # ~~>  recording times from origin of date and time
        ATs = []
        DTs = []
        ibar = 0
        pbar = ProgressBar(maxval=len(foundDataset)).start()
        for d in foundDataset:
            grbs = pygrib.open(d)
            for grb in grbs:
                c = str(grb.validityDate)
                ATs.append(datetime(int(c[:4]), int(c[4:6]), int(c[6:])) + \
                              timedelta(seconds=int(grb.validityTime*36)))
                DTs.append((ATs[-1]-AT0).total_seconds())
                break
            ibar += 1
            pbar.update(ibar)
        pbar.finish()
        print('      - finish date and time', ATs[-1])
        # ~~>  checking if the list is sorted
        if not all(ATs[i] < ATs[i+1] for i in range(len(ATs)-1)):
            raise Exception('... your dataset is not sorted. '
                            'Here is the time profile in seconds:\n'
                            '{}\n\n'.format(repr(DTs)))
        # ~~> filter requested times
        udates = [datetime(*[int(a) for a in d.split('-')]) \
                      for d in request['date'].split('/to/')]
        self.slf2d.tags = {'times':[]}
        udates[1] = udates[1]+timedelta(hours=24.)
        for i in range(len(ATs)):
            if udates[0] <= ATs[i] and ATs[i] <= udates[1]:
                self.slf2d.tags['times'].append(DTs[i])
                self.dataset.append(foundDataset[i])
        times = self.slf2d.tags['times']
        print('   +> actual timeline')
        print('      - start date and time  ', AT0+timedelta(seconds=times[0]))
        print('      - finish date and time ', AT0+timedelta(seconds=times[-1]))

        # ~> Other initialisations
        self.typ = stream

        # ~~> spatial sizes
        print('   +> checking out sizes')
        grbs = pygrib.open(self.dataset[0])
        for grb in grbs:
            self.missingValue = grb.missingValue
            self.scaleValuesBy = grb.scaleValuesBy  # TODO: use it
            self.offset = grb.offset                # TODO: use it
            #self.NX1D = grb.Nj
            #self.NY1D = grb.Ni
            break
        grbs.close()


    def openGRIB(self, fileName):

        self.slf2d.fole.update({'hook':open(fileName, 'wb')})
        self.slf2d.fole.update({'name':fileName})
        self.slf2d.fole.update({'endian':">"})     # big endian
        self.slf2d.fole.update({'float':('f', 4)})  # single precision

    def closeGRIB(self):
        self.slf2d.fole['hook'].close()

    def setGeometry(self):

        # ~~> header
        self.byrowdown = False

        # ~~> 2D grid
        print('   +> set the mesh and connectivity')
        x1, y1, x2, y2 = self.request['area'].split('/')
        grbs = pygrib.open(self.dataset[0])
        for grb in grbs:
            y,x = grb.latlons()
            self.MASKX = np.logical_and(float(x1)<=x[0], x[0]<=float(x2))
            lx = x[0][self.MASKX]
            if not np.any(self.MASKX):
                self.MASKX = np.logical_and(float(x1)<=x[0]-360., x[0]-360.<=float(x2))
                lx = x[0][self.MASKX]-360.
            if not np.any(self.MASKX):
                raise Exception('... your spatial range seems out of bound:\n       '
                                'you asked for [ {} - {}], while x is:\n       '
                                '{}\n\n'.format(x1,x2,repr(x)))
            self.NX1D = len(lx)
            self.MASKY = np.logical_and(float(y1)<=y.T[0], y.T[0]<=float(y2))
            ly = y.T[0][self.MASKY]
            if not np.any(self.MASKY):
                raise Exception('... your spatial range seems out of bound:\n       '
                                'you asked for [ {} - {}], while x is:\n       '
                                '{}\n\n'.format(y1, y2, repr(y)))
            self.NY1D = len(ly)
            if self.byrowdown:
                self.slf2d.MESHX = np.ravel(np.tile(lx, self.NY1D)\
                                            .reshape(self.NY1D, self.NX1D))
                self.slf2d.MESHY = np.ravel(np.tile(ly, self.NX1D)\
                                            .reshape(self.NX1D, self.NY1D).T)
            else:
                self.slf2d.MESHX = np.ravel(np.tile(lx, self.NY1D)\
                                            .reshape(self.NY1D, self.NX1D).T)
                self.slf2d.MESHY = np.ravel(np.tile(ly, self.NX1D)\
                                            .reshape(self.NX1D, self.NY1D))
            break
        grbs.close()

        self.slf2d.NPLAN = 1
        self.slf2d.NDP2 = 3
        self.slf2d.NDP3 = self.slf2d.NDP2
        self.slf2d.NPOIN2 = self.NX1D * self.NY1D
        self.slf2d.NPOIN3 = self.slf2d.NPOIN2
        self.slf2d.NELEM2 = 2*(self.NX1D-1)*(self.NY1D-1)
        self.slf2d.NELEM3 = self.slf2d.NELEM2

        # ~~> Connectivity - numbered by rows
        ielem = 0
        pbar = ProgressBar(maxval=self.slf2d.NELEM3).start()
        self.slf2d.IKLE3 = np.zeros((self.slf2d.NELEM3, self.slf2d.NDP3),
                                             dtype=np.int)
        if self.byrowdown:
            for j in range(1, self.NY1D):
                for i in range(1, self.NX1D):
                    ipoin = (j-1)*self.NX1D + i - 1
                    # ~~> first triangle
                    self.slf2d.IKLE3[ielem][0] = ipoin
                    self.slf2d.IKLE3[ielem][1] = ipoin + self.NX1D
                    self.slf2d.IKLE3[ielem][2] = ipoin + 1
                    ielem = ielem + 1
                    pbar.update(ielem)
                    # ~~> second triangle
                    self.slf2d.IKLE3[ielem][0] = ipoin + self.NX1D
                    self.slf2d.IKLE3[ielem][1] = ipoin + self.NX1D + 1
                    self.slf2d.IKLE3[ielem][2] = ipoin + 1
                    ielem = ielem + 1
                    pbar.update(ielem)
        else:
            for j in range(1, self.NY1D):
                for i in range(1, self.NX1D):
                    ipoin = j - 1 + (i- 1)*self.NY1D
                    # ~~> first triangle
                    self.slf2d.IKLE3[ielem][0] = ipoin
                    self.slf2d.IKLE3[ielem][1] = ipoin + 1
                    self.slf2d.IKLE3[ielem][2] = ipoin + self.NY1D
                    ielem = ielem + 1
                    pbar.update(ielem)
                    # ~~> second triangle
                    self.slf2d.IKLE3[ielem][0] = ipoin + self.NY1D
                    self.slf2d.IKLE3[ielem][1] = ipoin + 1
                    self.slf2d.IKLE3[ielem][2] = ipoin + self.NY1D + 1
                    ielem = ielem + 1
                    pbar.update(ielem)
        pbar.finish()

        # ~~> Boundaries
        self.slf2d.IPOB3 = np.zeros(self.slf2d.NPOIN3, dtype=np.int)

        if self.byrowdown:
            # ~~> around the box
            for i in range(self.NX1D):
                ipoin = i
                self.slf2d.IPOB3[i] = ipoin
            for i in range(self.NX1D):
                ipoin = self.NX1D + self.NY1D - 2 + i
                self.slf2d.IPOB3[self.NX1D*self.NY1D-i-1] = ipoin
            for j in range(1, self.NY1D-1):
                ipoin = j + self.NX1D - 1
                self.slf2d.IPOB3[(j+1)*self.NX1D-1] = ipoin
            for j in range(1, self.NY1D-1):
                ipoin = self.NY1D + 2 * self.NX1D + j - 3
                self.slf2d.IPOB3[self.NX1D*self.NY1D-j*self.NX1D-self.NX1D] = ipoin
        else:
            # ~~> around the box
            for j in range(self.NY1D):
                ipoin = j
                self.slf2d.IPOB3[j] = ipoin
            for j in range(self.NY1D):
                ipoin = self.NY1D + self.NX1D - 2 + j
                self.slf2d.IPOB3[self.NY1D*self.NX1D-j-1] = ipoin
            for i in range(1, self.NX1D-1):
                ipoin = i + self.NY1D - 1
                self.slf2d.IPOB3[(i+1)*self.NY1D-1] = ipoin
            for i in range(1, self.NX1D-1):
                ipoin = self.NX1D + 2 * self.NY1D + i - 3
                self.slf2d.IPOB3[self.NY1D*self.NX1D-i*self.NY1D-self.NY1D] = ipoin

        # ~~> Boundary points
        self.slf2d.IPARAM = [0, 0, 0, 0, 0, 0, 0,
                                    2*self.NX1D+2*(self.NY1D-2), 0, 1]

    def putGeometry(self, fileName):

        print('   +> writing up the geometry file')

        self.slf2d.fole = {}
        self.slf2d.fole.update({'hook':open(fileName, 'wb')})
        self.slf2d.fole.update({'name':fileName})
        self.slf2d.fole.update({'endian':">"})     # big endian
        self.slf2d.fole.update({'float':('f', 4)})  # single precision

        self.slf2d.VARNAMES = ['RANGE          ']
        self.slf2d.VARUNITS = ['UI             ']
        self.slf2d.NBV1 = len(self.slf2d.VARNAMES)
        self.slf2d.NVAR = self.slf2d.NBV1
        self.slf2d.VARINDEX = range(self.slf2d.NVAR)

        print('       - Write SELAFIN header')
        self.slf2d.appendHeaderSLF()

        # ~~> A few more number and a spectral template for input/output
        grbs = pygrib.open(self.dataset[0])
        for grb in grbs:
            numberOfDirections = grb.numberOfDirections
            numberOfFrequencies = grb.numberOfFrequencies
            break
        grbs.close()
        spec = np.zeros((numberOfDirections, numberOfFrequencies,
                              self.NX1D, self.NY1D),
                             dtype=np.float)
        var = np.zeros((self.NX1D, self.NY1D), dtype=np.float)

        print('       - Write SELAFIN core')
        ibar = 0
        pbar = ProgressBar(maxval=len(self.slf2d.tags['times'])).start()
        for itime in range(len(self.slf2d.tags['times'])):

            self.slf2d.appendCoreTimeSLF(self.slf2d.tags['times'][itime])
            grbs = pygrib.open(self.dataset[itime])
            for grb in grbs:
                ii = 0
                data = grb.values.data
                data[np.where(np.absolute(data) <= 0.001)] = np.nan
                data[np.where(data == self.missingValue)] = np.nan
                data = 10. ** data
                data[np.isnan(data)] = 0.
                for iy in range(len(self.MASKY)):
                    if self.MASKY[iy]:
                        spec[grb.directionNumber-1, grb.frequencyNumber-1, :, ii] = \
                              data[iy][self.MASKX]
                        ii += 1
            grbs.close()

            ibar += 1
            pbar.update(ibar)
            for ix in range(self.NX1D):
                for iy in range(self.NY1D):
                    var[ix, iy] = max(spec[:, :, ix, iy].ravel()) -\
                                      min(spec[:, :, ix, iy].ravel())
            self.slf2d.appendCoreVarsSLF([var.ravel()])

        pbar.finish()
        self.slf2d.fole['hook'].close()


    def setSpectral(self):

        print('   +> reseting the header of the spectral file')

        print('      - read the spectra definition')
        grbs = pygrib.open(self.dataset[0])
        for grb in grbs:
            self.numberOfDirections = grb.numberOfDirections
            self.numberOfFrequencies = grb.numberOfFrequencies
            self.freq = np.asarray(grb.scaledFrequencies, dtype=np.float) / \
                            grb.frequencyScalingFactor
            #  /!? only so that TOMAWAC works
            self.dirc = np.asarray(grb.scaledDirections, dtype=np.float) / \
                            grb.directionScalingFactor - 7.5
            break
        grbs.close()

        # ~~> sizes (spectral numbers)
        self.slf2d.NPLAN = 1
        self.slf2d.NDP2 = 4
        self.slf2d.NDP3 = self.slf2d.NDP2
        self.slf2d.NPOIN2 = self.numberOfDirections * self.numberOfFrequencies
        self.slf2d.NPOIN3 = self.slf2d.NPOIN2
        self.slf2d.NELEM2 = self.numberOfDirections * (self.numberOfFrequencies-1)
        self.slf2d.NELEM3 = self.slf2d.NELEM2
        self.slf2d.NPTFR = 2*self.numberOfDirections
        self.slf2d.IPARAM = [0, 0, 0, 0, 0, 0, 0, 2*self.numberOfDirections, 0, 1]


        # ~~> 2D grid (spectral grid) - TODO: use numpy here !
        self.slf2d.MESHX = np.zeros(self.slf2d.NPOIN2, dtype=np.float)
        self.slf2d.MESHY = np.zeros(self.slf2d.NPOIN2, dtype=np.float)
        print('      - set the mesh')
        ipoin = 0
        pbar = ProgressBar(maxval=self.slf2d.NPOIN2).start()
        for jf in range(self.numberOfFrequencies):
            for ii in range(self.numberOfDirections):
                self.slf2d.MESHX[ii+self.numberOfDirections*jf] = \
                          self.freq[jf]*math.sin(math.pi*self.dirc[ii]/180.)
                self.slf2d.MESHY[ii+self.numberOfDirections*jf] = \
                          self.freq[jf]*math.cos(math.pi*self.dirc[ii]/180.)
                ipoin += 1
                pbar.update(ipoin)
        pbar.finish()

        # ~~> Connectivity - TODO: use numpy here !
        print('      - set the connectivity')
        ielem = 0
        pbar = ProgressBar(maxval=self.slf2d.NELEM3).start()
        self.slf2d.IKLE3 = np.zeros((self.slf2d.NELEM3, self.slf2d.NDP3),
                                             dtype=np.int)
        for jf in range(self.numberOfFrequencies-1):
            for ii in range(self.numberOfDirections):
                self.slf2d.IKLE3[ielem][0] = (ii+1) % self.numberOfDirections + \
                                                      jf*self.numberOfDirections
                ielem += 1
        for ielem in range(self.slf2d.NELEM3):
            self.slf2d.IKLE3[ielem][1] = ielem
            self.slf2d.IKLE3[ielem][2] = ielem + self.numberOfDirections
            self.slf2d.IKLE3[ielem][3] = self.slf2d.IKLE3[ielem][0] + \
                                                  self.numberOfDirections
            pbar.update(ielem)
        pbar.finish()

        # ~~> Boundaries - TODO: use numpy here !
        pbar = ProgressBar(maxval=self.NX1D+self.NY1D).start()
        self.slf2d.IPOB3 = np.zeros(self.slf2d.NPOIN3, dtype=np.int)
        # ~~> along the ?-axis
        for ii in range(self.numberOfDirections):
            self.slf2d.IPOB3[ii] = ii
        for ii in range(self.numberOfDirections, 2*self.numberOfDirections):
            self.slf2d.IPOB3[ii] = self.numberOfDirections * \
                                          (self.numberOfFrequencies+1) - ii
        pbar.finish()


    def appendHeaderGRIB(self):

        self.slf2d.VARNAMES = []
        self.slf2d.VARUNITS = []
        if self.typ == 'wave':
            # TODO: codes for waves
            raise Exception('... waves, not coded yet')
            self.slf2d.VARNAMES = ['WAVE HEIGHT     ', \
                'WAVE PERIOD     ', 'WAVE DIRECTION  ']
            self.slf2d.VARUNITS = ['M               ', \
                'S               ', 'DEGREES         ']
            for var in self.slf2d.VARNAMES:
                print('    - ',var)
        elif self.typ == 'oper':
            for i in self.variables:
                if 151 == i:
                    self.slf2d.VARNAMES.append('SURFACE PRESSURE')
                    self.slf2d.VARUNITS.append('UI              ')
                if 165 == i:
                    self.slf2d.VARNAMES.append('WIND VELOCITY U ')
                    self.slf2d.VARUNITS.append('M/S             ')
                if 166 == i:
                    self.slf2d.VARNAMES.append('WIND VELOCITY V ')
                    self.slf2d.VARUNITS.append('M/S             ')
                if 167 == i:
                    self.slf2d.VARNAMES.append('AIR TEMPERATURE ')
                    self.slf2d.VARUNITS.append('DEGREES         ')
            for var in self.slf2d.VARNAMES:
                print('    - ', var)
        elif self.typ == 'spec':
            if 251 in self.variables:
                #self.slf2d.VARNAMES.append('WAVE SPECTRUM   ')
                #self.slf2d.VARUNITS.append('UI              ')
                for i in range(self.NX1D * self.NY1D):
                    self.slf2d.VARNAMES.append\
                              (('F PT '+str(i+1)+'                ')[:16])
                    self.slf2d.VARUNITS.append('UI              ')
            print('    - from ', self.slf2d.VARNAMES[0], ' to ',
                    self.slf2d.VARNAMES[-1])
        if self.slf2d.VARNAMES == []:
            raise Exception('... could not match requested valiable with type of file.\n\n')
        self.slf2d.NBV1 = len(self.slf2d.VARNAMES)
        self.slf2d.NVAR = self.slf2d.NBV1
        self.slf2d.VARINDEX = range(self.slf2d.NVAR)

        self.slf2d.appendHeaderSLF()

    def appendCoreTimeGRIB(self, itime):

        self.slf2d.appendCoreTimeSLF(self.slf2d.tags['times'][itime])

    def appendCoreVarsGRIB(self, itime):

        if self.typ == 'wave':
            pass
            # ~~> WAVE HEIGHT == 'swh'
            # ~~> SIGNIFICANT WAVE PERIOD == 'mwp'
            # ~~> MEAN WAVE DIRECTION == 'mwd'

        elif self.typ == 'oper':
            var2d = np.zeros((self.slf2d.NVAR, self.slf2d.NPOIN2), dtype=np.float)
            grbs = pygrib.open(self.dataset[itime])
            for grb in grbs:
                if grb.indicatorOfParameter in self.variables:
                    jvar = self.variables.index(grb.indicatorOfParameter)
                    var2d[jvar, :] = np.ravel(grb.values.T)
            grbs.close()
            for jvar in range(self.slf2d.NVAR):
                self.slf2d.appendCoreVarsSLF([var2d[jvar, :]])

        elif self.typ == 'spec':

            spec = np.zeros((self.numberOfDirections, self.numberOfFrequencies,
                                  self.NX1D, self.NY1D),
                                 dtype=np.float)
            grbs = pygrib.open(self.dataset[itime])
            ibar = 0
            maxval = self.numberOfDirections*self.numberOfFrequencies
            pbar = ProgressBar(maxval=maxval).start()
            for grb in grbs:
                ii = 0
                data = grb.values.data
                data[np.where(np.absolute(data) <= 0.001)] = np.nan
                data[np.where(data == self.missingValue)] = np.nan
                data = 10. ** data
                data[np.isnan(data)] = 0.
                for iy in range(len(self.MASKY)):
                    if self.MASKY[iy]:
                        spec[grb.directionNumber-1, grb.frequencyNumber-1, :, ii] = \
                                  data[iy][self.MASKX]
                        ii += 1
                ibar += 1
                pbar.update(ibar)
            pbar.finish()
            grbs.close()

            for ix in range(self.NX1D):
                for iy in range(self.NY1D):
                    self.slf2d.appendCoreVarsSLF([np.ravel(spec[:, :, ix, iy].T)])

    def putContent(self, fileName, showbar=True):

        self.openGRIB(fileName)

        print('     +> Write SELAFIN header')
        self.appendHeaderGRIB()

        print('     +> Write SELAFIN core')
        #if showbar: pbar = ProgressBar(maxval=len(self.dataset)).start()
        for itime in range(len(self.dataset)):
            seconds = int(self.slf2d.tags['times'][itime])
            AT = (datetime(*self.slf2d.DATETIME) + timedelta(seconds=seconds))\
                  .timetuple()[0:6]
            print("        - "+ str(AT[2])+"-"+str(AT[1])+"-"+str(AT[0])+" "+
                    str(AT[3])+":"+str(AT[4])+":"+str(AT[5]))
            self.appendCoreTimeGRIB(itime)
            self.appendCoreVarsGRIB(itime)
            #if showbar: pbar.update(itime)
        #if showbar: pbar.finish()

        self.closeGRIB()

