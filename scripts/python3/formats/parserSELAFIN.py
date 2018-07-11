r"""@author Christopher J. Cawthorn and Sebastien E. Bourban

    @brief Tools for handling SELAFIN files and TELEMAC binary related in python

    @details Contains read/write functions for binary (big-endian) SELAFIN files

"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
from struct import unpack
import sys
import numpy as np
# ~~> dependencies towards other modules
# ~~> dependencies towards other pytel/modules
from utils.progressbar import ProgressBar

# _____                   __________________________________________
# ____/ Global Variables /_________________________________________/
#

# _____                  ___________________________________________
# ____/ General Toolbox /__________________________________________/
#

def subsetVariablesSLF(vrs, all_vars):
    ids = []
    names = []
    # vrs has the form "var1:object;var2:object;var3;var4"
    # /!\ the ; separator might be a problem for command line action
    variable = vrs.replace(',', ';').split(';')
    for ivar in range(len(variable)):
        var_name = variable[ivar].split(':')[0]
        for jvar in range(len(all_vars)):
            if var_name.lower() in str(all_vars[jvar].lower()):  #.strip()
                ids.append(jvar)
                names.append(all_vars[jvar].strip())
    if len(ids) < len(variable):
        raise Exception("... Could not find {} in {}"
                        "   +> may be you forgot to switch name spaces into "
                        "underscores in your command ?"
                        "".format(str(variable),str(all_vars)))
    return ids, names

def getValueHistorySLF(hook, tags, time, support, NVAR, NPOIN3, NPLAN,
                       t1):
    r"""
        Extraction of time series at points.
        A point could be:
        (a) A point could be a node 2D associated with one or more plan number
        (b) A pair (x,y) associated with one or more plan number
/!\   Vertical interpolation has not been implemented yet.
        Arguments:
        - time: the discrete list of time frame to extract from the time history
        - support: the list of points
        - varsIndexes: the index in the NVAR-list to the variable to extract
    """
    (varsIndexes, varsName) = t1
    f = hook['hook']
    endian = hook['endian']
    ftype, fsize = hook['float']

    # ~~ Total size of support ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lens = 0
    for _, zep in support:
        lens += len(zep)

    # ~~ Extract time profiles ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    z = np.zeros((len(varsIndexes), lens, len(time)))
    if fsize == 4:
        z = np.zeros((len(varsIndexes), lens, len(time)), dtype=np.float32)
    else:
        z = np.zeros((len(varsIndexes), lens, len(time)), dtype=np.float64)
    for itime in range(len(time)): # it is from 0 to len(time)-1
        # time[itime] is the frame to be extracted
        f.seek(tags['cores'][time[itime]])
        f.seek(4+fsize+4, 1) # the file pointer is initialised
        for ivar in range(NVAR): # ivar is from 0 to NVAR-1
            # the file pointer advances through all records to keep on track
            f.seek(4, 1)
            if ivar in varsIndexes: # extraction of a particular variable
                varsor = unpack(endian+str(NPOIN3)+ftype, f.read(fsize*NPOIN3))
                jvar = varsIndexes.index(ivar)
                # ipt is from 0 to lens-1
                # (= all points extracted and all plans extracted)
                ipt = 0
                for x_y, zep in support:
                    # xp is a pair (x,y) and you need interpolation
                    if type(x_y) == type(()):
                        # /!\ only list of plans is allowed for now
                        for plan in zep:
                            z[jvar][ipt][itime] = 0.
                            l_n, b_n = x_y
                            for inod in range(len(b_n)):
                                z[jvar][ipt][itime] += \
                                   b_n[inod]*varsor[l_n[inod]+plan*NPOIN3//NPLAN]
                            ipt += 1 # ipt advances to keep on track
                    else:
                        # /!\ only list of plans is allowed for now
                        for plan in zep:
                            z[jvar][ipt][itime] = varsor[x_y+plan*NPOIN3//NPLAN]
                            ipt += 1 # ipt advances to keep on track
            else:
                # the file pointer advances through all records to keep on track
                f.seek(fsize*NPOIN3, 1)
            f.seek(4, 1)

    return z

def getEdgesSLF(IKLE, MESHX, MESHY, showbar=True):

    try:
        from matplotlib.tri import Triangulation
        edges = Triangulation(MESHX, MESHY, IKLE).get_cpp_triangulation()\
                                                              .get_edges()
    except:
        edges = []
        ibar = 0
        if showbar:
            pbar = ProgressBar(maxval=len(IKLE)).start()
        for elem in IKLE:
            ibar += 1
            if showbar:
                pbar.update(ibar)
            if [elem[0], elem[1]] not in edges:
                edges.append([elem[1], elem[0]])
            if [elem[1], elem[2]] not in edges:
                edges.append([elem[2], elem[1]])
            if [elem[2], elem[0]] not in edges:
                edges.append([elem[0], elem[2]])
        if showbar:
            pbar.finish()

    return edges

def getNeighboursSLF(IKLE, MESHX, MESHY, showbar=True):

    try:
        from matplotlib.tri import Triangulation
        neighbours = Triangulation(MESHX, MESHY, IKLE).get_cpp_triangulation()\
                                                      .get_neighbors()
    except:
        insiders = {}
        bounders = {}
        ibar = 0
        if showbar:
            pbar = ProgressBar(maxval=(3*len(IKLE))).start()
        for elem, i in zip(IKLE, range(len(IKLE))):
            n_k = bounders.keys()
            for k in [0, 1, 2]:
                ibar += 1
                if showbar:
                    pbar.update(ibar)
                if (elem[k], elem[(k+1)%3]) not in n_k:
                    bounders.update({(elem[(k+1)%3], elem[k]):i})
                else:
                    j = bounders[(elem[k], elem[(k+1)%3])]
                    insiders.update({(elem[k], elem[(k+1)%3]):[i, j]})
                    del bounders[(elem[k], elem[(k+1)%3])]
        ibar = 0
        neighbours = - np.ones((len(IKLE), 3), dtype=np.int)
        for elem, i in zip(IKLE, range(len(IKLE))):
            for k in [0, 1, 2]:
                ibar += 1
                if showbar:
                    pbar.update(ibar)
                if (elem[k], elem[(k+1)%3]) in insiders:
                    a, b = insiders[(elem[k], elem[(k+1)%3])]
                    if a == i:
                        neighbours[i][k] = b
                    if b == i:
                        neighbours[i][k] = a
                if (elem[(k+1)%3], elem[k]) in insiders:
                    a, b = insiders[(elem[(k+1)%3], elem[k])]
                    if a == i:
                        neighbours[i][k] = b
                    if b == i:
                        neighbours[i][k] = a
        if showbar:
            pbar.finish()

    return neighbours

def getValuePolylineSLF(hook, tags, time, support, NVAR, NPOIN3, NPLAN,
                        t1):
    r"""
        Extraction of longitudinal profiles along lines.
        A line is made of points extracted from sliceMesh:
        A point is a pair (x,y) associated with one or more plan number
/!\   Vertical interpolation has not been implemented yet.
        Arguments:
        - time: the discrete list of time frame to extract from the time history
        - support: the list of points intersecting th mesh
        - varsIndexes: the index in the NVAR-list to the variable to extract
    """
    (varsIndexes, varsName) = t1
    f = hook['hook']
    endian = hook['endian']
    ftype, fsize = hook['float']

    # ~~ Total size of support ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lens = len(support[0][1])

    # ~~ Extract time profiles ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if fsize == 4:
        z = np.zeros((len(varsIndexes), len(time), lens, len(support)),
                     dtype=np.float32)
    else:
        z = np.zeros((len(varsIndexes), len(time), lens, len(support)),
                     dtype=np.float64)
    # ~~ Extract data along line ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for itime in range(len(time)): # it is from 0 to len(time)-1
        # time[itime] is the frame to be extracted
        f.seek(tags['cores'][time[itime]])
        f.read(4+fsize+4) # the file pointer is initialised
        for ivar in range(NVAR): # ivar is from 0 to NVAR-1
            # the file pointer advances through all records to keep on track
            f.read(4)
            if ivar in varsIndexes: # extraction of a particular variable
                VARSOR = unpack(endian+str(NPOIN3)+ftype, f.read(fsize*NPOIN3))
                # ipt is from 0 to lens-1
                # (= all points extracted and all plans extracted)
                for ipt in range(len(support)):
                    x_y, zep = support[ipt]
                    # /!\ only list of plans is allowed for now
                    for ipl in range(len(zep)):
                        z[varsIndexes.index(ivar)][itime][ipl][ipt] = 0.
                        l_n, b_n = x_y
                        for inod in range(len(b_n)):
                            z[varsIndexes.index(ivar)][itime][ipl][ipt] += \
                               b_n[inod]*VARSOR[l_n[inod]+zep[ipl]*NPOIN3//NPLAN]
            else:
                # the file pointer advances through all records to keep on track
                f.read(fsize*NPOIN3)
            f.read(4)

    return z

def getValuePolyplanSLF(hook, tags, time, support, NVAR, NPOIN3, NPLAN,
                        t1):
    r"""
        Extraction of variables at a list of times on a list of planes.
        A plane is an integer
/!\   Vertical interpolation has not been implemented yet.
        Arguments:
        - time: the discrete list of time frame to extract from the time history
        - support: the list of planes
        - varsIndexes: the index in the NVAR-list to the variable to extract
    """
    (varsIndexes, varsName) = t1
    f = hook['hook']
    endian = hook['endian']
    ftype, fsize = hook['float']

    # ~~ Extract planes ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if fsize == 4:
        z = np.zeros((len(varsIndexes), len(time), len(support), NPOIN3//NPLAN),
                     dtype=np.float32)
    else:
        z = np.zeros((len(varsIndexes), len(time), len(support), NPOIN3//NPLAN),
                     dtype=np.float64)
    # ~~ Extract data on several planes ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for itime in range(len(time)): # it is from 0 to len(time)-1
        # time[itime] is the frame to be extracted
        f.seek(tags['cores'][time[itime]])
        f.read(4+fsize+4) # the file pointer is initialised
        for ivar in range(NVAR): # ivar is from 0 to NVAR-1
            # the file pointer advances through all records to keep on track
            f.read(4)
            if ivar in varsIndexes: # extraction of a particular variable
                varsor = unpack(endian+str(NPOIN3)+ftype, f.read(fsize*NPOIN3))
                # ipt is from 0 to len(support) (= all plans extracted)
                for ipl in range(len(support)):
                    z[varsIndexes.index(ivar)][itime][ipl] = \
                      varsor[support[ipl]*NPOIN3//NPLAN:\
                             (support[ipl]+1)*NPOIN3//NPLAN]
            else:
                # the file pointer advances through all records to keep on track
                f.read(fsize*NPOIN3)
            f.read(4)

    return z

def getEndianFromChar(f, nchar):
    pointer = f.tell()
    endian = ">" # "<" means little-endian, ">" means big-endian
    l, _, chk = unpack(endian+'i'+str(nchar)+'si', f.read(4+nchar+4))
    if chk != nchar:
        endian = "<"
        f.seek(pointer)
        l, _, chk = unpack(endian+'i'+str(nchar)+'si', f.read(4+nchar+4))
    if l != chk:
        raise Exception('... Cannot read {} characters from your binary file'
                        '    +> Maybe it is the wrong file format ?'
                        ''.format(str(nchar)))
    f.seek(pointer)
    return endian

def getFloatTypeFromFloat(f, endian, nfloat):
    pointer = f.tell()
    ifloat = 4
    cfloat = 'f'
    l = unpack(endian+'i', f.read(4))
    if l[0] != ifloat*nfloat:
        ifloat = 8
        cfloat = 'd'
    _ = unpack(endian+str(nfloat)+cfloat, f.read(ifloat*nfloat))
    chk = unpack(endian+'i', f.read(4))
    if l != chk:
        raise Exception('... Cannot read {} floats from your binary file'
                        '     +> Maybe it is the wrong file format ?'
                        ''.format(str(nfloat)))
    f.seek(pointer)
    return cfloat, ifloat

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban"
__date__ = "$09-Sep-2011 08:51:29$"

