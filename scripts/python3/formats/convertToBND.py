#!/usr/bin/env python
r"""@author TELEMAC-MASCARET Consortium

    @brief
        Beware the the variables number / names are set in the code below.
        Creates a binary liquid boundary file from a global model (SLF form)
          by interpolating on a given GEO model domain. The time series in
          the BND file are extracted only at liquid nodes as defined in the
          CONLIM file.

    @history 02/12/2013 -- Juliette C.E. Parisi
        Created draft script to write the binary liquid boundary file
            on the basis of the HYCOM global model results

    @history 11/11/2014 -- Sebastien E. Bourban
        Heavy modifictaions to make it generic and in order to
            correctly fill-in the IPOBO and the IKLE in both 2D and 3D
            based on fancy numpy programing.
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
from argparse import ArgumentParser, RawDescriptionHelpFormatter
from formats.SELAFIN import SELAFIN
from formats.CONLIM import CONLIM
from formats.parserSELAFIN import subsetVariablesSLF, getValueHistorySLF
from pretel.meshes import xysLocateMesh

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#
__author__ = "Juliette C.E. Parisi"
__date__ = "$02-Dec-2013 15:09:48$"

def generateBND_parser(parser):
    # TODO: Better help for arguments
    parser.add_argument(\
        "cliFile", default='',
        help='Open boundary')
    parser.add_argument(\
        "geoFile", default='',
        help='Geometry file')
    parser.add_argument(\
        "slfFile", default='',
        help='Result file')
    parser.add_argument(\
        "bndFile", default='',
        help='Ouput BND file')

    return parser


def generateBND(cliFile, geoFile, slfFile, bndFile):
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ cli+slf new mesh ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if not path.exists(cliFile):
        raise Exception('... the provided cliFile does not seem to exist:'
                        ' {}\n\n'.format(cliFile))
    if not path.exists(geoFile):
        raise Exception('... the provided geoFile does not seem to exist: '
                        '{}\n\n'.format(geoFile))

    # Read the new CLI file to get boundary node numbers
    print('   +> getting hold of the CONLIM file and of its liquid boundaries')
    cli = CONLIM(cliFile)
    # Keeping only open boundary nodes
    BOR = np.extract(cli.BOR['lih'] != 2, cli.BOR['n'])

    # Find corresponding (x,y) in corresponding new mesh
    print('   +> getting hold of the GEO file and of its bathymetry')
    geo = SELAFIN(geoFile)
    xys = np.vstack((geo.MESHX[BOR-1], geo.MESHY[BOR-1])).T
    _ = geo.getVariablesAt(0,
                           subsetVariablesSLF("BOTTOM: ", geo.VARNAMES)[0])[0]

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ slf existing res ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if not path.exists(slfFile):
        raise Exception('... the provided slfFile does not seem to exist: '
                        '{}\n\n'.format(slfFile))
    slf = SELAFIN(slfFile)
    slf.setKDTree()
    slf.setMPLTri()

    print('   +> support extraction')
    # Extract triangles and weigths in 2D
    support2d = []
    ibar = 0
    pbar = ProgressBar(maxval=len(xys)).start()
    for xyi in xys:
        support2d.append(xysLocateMesh(xyi, slf.IKLE2, slf.MESHX, slf.MESHY,
                                       slf.tree, slf.neighbours))
        ibar += 1
        pbar.update(ibar)
    pbar.finish()
    if slf.NPLAN==1:
        print('Input file is 2D. Interpolation not supported!')
        raise
    # Extract support in 3D
    support3d = list(zip(support2d, len(xys)*[range(slf.NPLAN)]))

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ writes BND header ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    bnd = SELAFIN('')
    bnd.fole = {}
    bnd.fole.update({'hook':open(bndFile, 'wb')})
    bnd.fole.update({'name':bndFile})
    bnd.fole.update({'endian':">"})     # big endian
    bnd.fole.update({'float':('f', 4)})  # single precision

    # Meta data and variable names
    bnd.TITLE = ''
    bnd.NBV1 = 5
    # /!\ ELEVATION has to be the first variable
    # (for possible vertical re-interpolation within TELEMAC)
    bnd.VARNAMES = ['ELEVATION Z     ',
                    'VELOCITY U      ', 'VELOCITY V      ',
                    'SALINITY        ', 'TEMPERATURE     ']
    bnd.VARUNITS = ['M               ',
                    'M/S             ', 'M/S             ',
                    '                ', '                ']
    bnd.NVAR = bnd.NBV1
    bnd.VARINDEX = range(bnd.NVAR)

    # Sizes and mesh connectivity
    bnd.NPLAN = slf.NPLAN
    bnd.NDP2 = 2
    bnd.NDP3 = 4
    bnd.NPOIN2 = len(BOR)
    bnd.NPOIN3 = bnd.NPOIN2*slf.NPLAN
    bnd.IPARAM = [0, 0, 0, 0, 0, 0, bnd.NPLAN, 0, 0, 1]
    bnd.IPOB2 = BOR   # /!\ Note that IPOBO keeps the original numbering
    print('   +> masking and setting connectivity')
    # Set the array that only includes elements of geo.IKLE2
    # with at least two nodes in BOR
    array_1d = np.in1d(geo.IKLE2, np.sort(BOR-1))
    MASK = geo.IKLE2[np.where(np.sum(array_1d.reshape(geo.NELEM2, geo.NDP2),
                                     axis=1) == 2)]
    # this IKLE2 keeps the original numbering
    IKLE2 = np.ravel(MASK)[np.in1d(MASK, np.sort(BOR-1))].reshape(len(MASK), 2)
    # ~~> re-numbering IKLE2 as a local connectivity matrix
    KNOLG, _ = np.unique(np.ravel(IKLE2), return_index=True)
    KNOGL = dict(zip(KNOLG, range(len(KNOLG))))
    bnd.IKLE2 = - np.ones_like(IKLE2, dtype=np.int)
    for k in range(len(IKLE2)):
        # /!\ bnd.IKLE2 has a local numbering, fit to the boundary elements
        bnd.IKLE2[k] = [KNOGL[IKLE2[k][0]], KNOGL[IKLE2[k][1]]]
    # Last few numbers
    bnd.NELEM2 = len(bnd.IKLE2)
    if slf.NPLAN > 1:
        bnd.NELEM3 = bnd.NELEM2*(slf.NPLAN-1)
    else:
        bnd.NELEM3 = bnd.NELEM2
    # 3D structures
    if slf.NPLAN > 1:
        bnd.IPOB3 = np.ravel(np.add(np.repeat(bnd.IPOB2, slf.NPLAN)\
                                                .reshape((bnd.NPOIN2, slf.NPLAN)),
                                    bnd.NPOIN2*np.arange(slf.NPLAN)).T)
        bnd.IKLE3 = \
            np.repeat(bnd.NPOIN2*np.arange(slf.NPLAN-1),
                      bnd.NELEM2*bnd.NDP3)\
              .reshape((bnd.NELEM2*(slf.NPLAN-1), bnd.NDP3)) + \
            np.tile(np.add(np.tile(bnd.IKLE2, 2),
                           np.repeat(bnd.NPOIN2*np.arange(2), bnd.NDP2)),
                    (slf.NPLAN-1, 1))
    else:
        bnd.IPOB3 = bnd.IPOB2
        bnd.IKLE3 = bnd.IKLE2
    # Mesh coordinates
    bnd.MESHX = geo.MESHX[BOR-1]
    bnd.MESHY = geo.MESHY[BOR-1]

    print('   +> writing header')
    # Write header
    bnd.appendHeaderSLF()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ writes BND core ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    print('   +> setting variables')
    # TIME and DATE extraction
    bnd.DATETIME = slf.DATETIME
    bnd.tags['times'] = slf.tags['times']
    # VARIABLE extraction
    vrs = subsetVariablesSLF("ELEVATION Z: ;VELOCITY U: ;VELOCITY V: "\
                                      ";SALINITY: ;TEMPERATURE: ", slf.VARNAMES)

    # Read / Write data, one time step at a time to support large files
    print('   +> reading / writing variables')
    pbar = ProgressBar(maxval=len(slf.tags['times'])).start()
    zeros = np.zeros((bnd.NPOIN3, 1), dtype=np.float)
    for t in range(len(slf.tags['times'])):
        data = getValueHistorySLF(slf.file, slf.tags, [t], support3d, slf.NVAR,
                                  slf.NPOIN3, slf.NPLAN, vrs)
        data[3] = np.maximum(data[3], zeros)
        data[4] = np.maximum(data[4], zeros)
        d = np.reshape(np.transpose(np.reshape(np.ravel(data),
                                               (bnd.NVAR, bnd.NPOIN2,
                                                bnd.NPLAN)),
                                    (0, 2, 1)),
                       (bnd.NVAR, bnd.NPOIN3))
        bnd.appendCoreTimeSLF(t)
        bnd.appendCoreVarsSLF(d)
        pbar.update(t)
    pbar.finish()

    # Close bndFile
    bnd.fole['hook'].close()
