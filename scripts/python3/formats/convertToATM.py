r"""@author Sebastien E. Bourban

    @note ... this work is based on a collaborative effort between
  .________.                                                          ,--.
  |        |                                                      .  (  (
  |,-.    /   HR Wallingford                EDF - LNHE           / \_ \_/ .--.
  /   \  /    Howbery Park,                 6, quai Watier       \   )   /_   )
    ,.  `'     Wallingford, Oxfordshire      78401 Cedex           `-'_  __ `--
  /  \   /    OX10 8BA, United Kingdom      Chatou, France        __/ \ \ `.
 /    `-'|    www.hrwallingford.com         innovation.edf.com   |    )  )  )
!________!                                                        `--'   `--

    @brief
        Beware the the variables number / names are set in the code below.
        Creates an atmospheric condition file from a global model (SLF form)
          by interpolating on a given GEO model domain.

    @history 16/12/2014 -- Sebastien E. Bourban
        Created from convertINI.py and createBND.py
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from os import path
import numpy as np
# ~~> dependencies towards other pytel scripts
sys.path.append(path.join(path.dirname(sys.argv[0]), '..'))
from utils.progressbar import ProgressBar
from formats.convertUTM import toLatLong
from formats.SELAFIN import SELAFIN
from formats.parserSELAFIN import subsetVariablesSLF, getValueHistorySLF
from pretel.meshes import xysLocateMesh

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#
__author__ = "S.E.Bourban"
__date__ = "$16-Dec-2014 15:09:48$"

def generateATM_parser(parser):
    """
    """
    parser.add_argument(\
         "geoFile", default='',
         help="Geometry file on wich to map the weather type file")
    parser.add_argument(\
         "slfFile", default='',
         help="Weather data file from which to extract weather informations")
    parser.add_argument(\
         "atmFile", default='',
         help="Output file containing the weather information applied on the "
              "geometry file")
    parser.add_argument(\
            "--ll2utm", dest="ll2utm", default=None,
            help="assume outer file is in lat-long and open-bound file in UTM")

    return parser

def generateATM(geoFile, slfFile, atmFile, ll2utm):

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ slf new mesh ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if not path.exists(geoFile):
        raise Exception('... the provided geoFile does not '
                        'seem to exist: {}\n\n'.format(geoFile))

# Find corresponding (x,y) in corresponding new mesh
    print('   +> getting hold of the GEO file')
    geo = SELAFIN(geoFile)
    if ll2utm != None:
        zone = int(ll2utm)
        x, y = toLatLong(geo.MESHX, geo.MESHY, zone)
    else:
        x = geo.MESHX
        y = geo.MESHY
    xys = np.vstack((x, y)).T

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ slf existing res ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if not path.exists(slfFile):
        raise Exception('... the provided slfFile does not seem to exist: '
                        '{}\n\n'.format(slfFile))
    slf = SELAFIN(slfFile)
    slf.setKDTree()
    slf.setMPLTri()

    print('   +> support extraction')
    # Extract triangles and weights in 2D
    support2d = []
    ibar = 0
    pbar = ProgressBar(maxval=len(xys)).start()
    for xyi in xys:
        support2d.append(xysLocateMesh(xyi, slf.IKLE2, slf.MESHX, slf.MESHY,
                                       slf.tree, slf.neighbours))
        ibar += 1
        pbar.update(ibar)
    pbar.finish()
    # Extract support in 3D
    support3d = list(zip(support2d, len(xys)*[range(slf.NPLAN)]))

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ writes ATM header ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    atm = SELAFIN('')
    atm.fole = {}
    atm.fole.update({'hook':open(atmFile, 'wb')})
    atm.fole.update({'name':atmFile})
    atm.fole.update({'endian':">"})     # big endian
    atm.fole.update({'float':('f', 4)})  # single precision

    # Meta data and variable names
    atm.TITLE = ''
    atm.VARNAMES = []
    atm.VARUNITS = []
    if 'WIND VELOCITY U ' in slf.VARNAMES:
        atm.VARNAMES.append('WIND VELOCITY U ')
        atm.VARUNITS.append('M/S             ')
    if 'WIND VELOCITY V ' in slf.VARNAMES:
        atm.VARNAMES.append('WIND VELOCITY V ')
        atm.VARUNITS.append('M/S             ')
    if 'SURFACE PRESSURE' in slf.VARNAMES:
        atm.VARNAMES.append('SURFACE PRESSURE')
        atm.VARUNITS.append('UI              ')
    if 'AIR TEMPERATURE ' in slf.VARNAMES:
        atm.VARNAMES.append('AIR TEMPERATURE ')
        atm.VARUNITS.append('DEGREES         ')
    if not atm.VARNAMES:
        print('There are no meteorological variables to convert!')
        raise
    atm.NBV1 = len(atm.VARNAMES)
    atm.NVAR = atm.NBV1
    atm.VARINDEX = range(atm.NVAR)

    # Sizes and mesh connectivity
    atm.NPLAN = slf.NPLAN          # it should be 2D but why the heack not ...
    atm.NDP2 = slf.NDP2
    atm.NDP3 = slf.NDP3
    atm.NPOIN2 = geo.NPOIN2
    atm.NPOIN3 = geo.NPOIN2*atm.NPLAN
    atm.NELEM2 = geo.NELEM2

    print('   +> setting connectivity')
    if atm.NPLAN > 1:
        atm.NELEM3 = geo.NELEM2*(atm.NPLAN-1)
        atm.IKLE2 = geo.IKLE2
        atm.IKLE3 = \
            np.repeat(geo.NPOIN2*np.arange(atm.NPLAN-1),
                      geo.NELEM2*atm.NDP3)\
              .reshape((geo.NELEM2*(atm.NPLAN-1), atm.NDP3)) + \
            np.tile(np.add(np.tile(geo.IKLE2, 2),
                           np.repeat(geo.NPOIN2*np.arange(2),
                                     geo.NDP2)),
                    (atm.NPLAN-1, 1))
        atm.IPOB2 = geo.IPOB2
        atm.IPOB3 = np.ravel(np.add(np.repeat(geo.IPOB2, atm.NPLAN)\
                                      .reshape((geo.NPOIN2, atm.NPLAN)),
                                    geo.NPOIN2*np.arange(atm.NPLAN)).T)
    else:
        atm.NELEM3 = geo.NELEM2
        atm.IKLE2 = geo.IKLE2
        atm.IKLE3 = geo.IKLE3
        atm.IPOB2 = geo.IPOB2
        atm.IPOB3 = geo.IPOB3
    atm.IPARAM = [0, 0, 0, 0, 0, 0, 0, np.count_nonzero(atm.IPOB2), 0, 1]

    # Mesh coordinates
    atm.MESHX = geo.MESHX
    atm.MESHY = geo.MESHY

    print('   +> writing header')
    # Write header
    atm.appendHeaderSLF()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ writes ATM core ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    print('   +> setting variables')
    # TIME and DATE extraction
    atm.DATETIME = slf.DATETIME
    atm.tags['times'] = slf.tags['times']
    # VARIABLE extraction
    vrs = subsetVariablesSLF(';'.join([var+': ' for var in atm.VARNAMES]),
                             slf.VARNAMES)

    # Read / Write data, one time step at a time to support large files
    pbar = ProgressBar(maxval=len(slf.tags['times'])).start()
    for t in range(len(slf.tags['times'])):

        data = getValueHistorySLF(slf.file, slf.tags, [t], support3d, slf.NVAR,
                                  slf.NPOIN3, slf.NPLAN, vrs)
        # special cases ?
        atm.appendCoreTimeSLF(t)
        atm.appendCoreVarsSLF(np.reshape(np.transpose(\
                  np.reshape(np.ravel(data),
                             (atm.NVAR, atm.NPOIN2, atm.NPLAN)),
                  (0, 2, 1)),
                                         (atm.NVAR, atm.NPOIN3)))
        pbar.update(t)
    pbar.finish()

    # Close atmFile
    atm.fole['hook'].close()
