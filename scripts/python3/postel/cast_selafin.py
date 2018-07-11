r"""@author TELEMAC-MASCARET Consortium

    @note ... this work is based on a collaborative effort between
                 TELEMAC-MASCARET consortium members
    @brief Class to cast SERAFIN format
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
import numpy as np
# ~~> dependencies towards other pytel/modules
from utils.parserStrings import parseArrayFrame, parseArrayPoint
from formats.SELAFIN import SELAFIN
from formats.parserSELAFIN import getValueHistorySLF, \
                                  getValuePolylineSLF, \
                                  subsetVariablesSLF, \
                                  getValuePolyplanSLF
from pretel.meshes import xysLocateMesh, sliceMesh
from postel.mycast import what_time_slf

class CastSelafin(SELAFIN):

    # ~~> Standard SELAFIN file
    #def __init__(self,f):
    #   SELAFIN.__init__(self,f)

    def castHistoryAtPoints(self, what_vars, what_time, what_points):

        # ~~> Extract data
        # what_vars: list of pairs variables:support delimited by ';'
        # (/!\ support is ignored)
        vars = subsetVariablesSLF(what_vars, self.VARNAMES)
        # what_time: list of frames or (times,) delimited by ';'
        t = parseArrayFrame(what_time, len(self.tags['cores']))
        # what_points: could be list delimited by ';', of:
        #    + points (x;y),
        #    + 2D points (x;y) bundled within (x;y)#n or
        #      (x;y)@d#n, delimited by ';'
        #      where n is a plan number and d is depth from that plane
        #      (or the surface by default)
        support2d = []
        zps = []
        pAP = parseArrayPoint(what_points, self.NPLAN)
        for xyi, zpi in pAP:
            if isinstance(xyi, tuple):
                support2d.append(xysLocateMesh(xyi, self.IKLE2, self.MESHX,
                                               self.MESHY, self.tree,
                                               self.neighbours))
            else:
                support2d.append(xyi)
            zps.append(zpi)
        support3d = list(zip(support2d, zps))
        # - support2d[i][0] is either the node or the triplet of nodes for each
        #   element including (x,y)
        # - support2d[i][1] is the plan or depth definition
        data = getValueHistorySLF(self.file, self.tags, t, support3d, self.NVAR,
                                  self.NPOIN3, self.NPLAN, vars)

        # ~~> Draw/Dump data
        return ('Time (s)', self.tags['times'][t]), \
            [('', [n.replace(' ', '_').replace(',', ';') for n in vars[1]], \
            [(str(n[0])+':'+str(m)).replace(' ', '').replace(',', ';') \
            for n in pAP for m in n[1]], \
            data)]

    def castProfileAtPolyline(self, what_vars, what_time, what_points):

        # ~~> Extract data
        # what['vars']: list of pairs variables:support2d delimited by ';'
        vars = subsetVariablesSLF(what_vars, self.VARNAMES)
        # what['time']: list of frames or (times,) delimited by ';'
        t = parseArrayFrame(what_time, len(self.tags['cores']))
        # what['extract']: could be list delimited by ';', of:
        #    + points (x;y),
        #    + 2D points (x;y) bundled within (x;y)#n or (x;y)@d#n, delimited by
        #      ';'
        #      where n is a plan number and d is depth from that plane (or the
        #      surface by default)
        xyo = []
        zpo = []
        for xyi, zpi in parseArrayPoint(what_points, self.NPLAN):
            if type(xyi) == type(()):
                xyo.append(xyi)
            else:
                xyo.append((self.MESHX[xyi], self.MESHY[xyi]))
            for p in zpi: # /!\ common definition of plans
                if p not in zpo:
                    zpo.append(p) # /!\ only allowing plans for now
        xys, support2d = sliceMesh(xyo, self.IKLE2, self.MESHX, self.MESHY,
                                   self.tree)
        # - support2d[i][0] is either the douplets of nodes for each edges
        #   crossing with the polyline
        # - support2d[i][1] is the plan or depth definition
        # common vertical definition to all points
        support3d = [(s2d, zpo) for s2d in support2d]
        data = getValuePolylineSLF(self.file, self.tags, t, support3d,
                                   self.NVAR, self.NPOIN3, self.NPLAN, vars)
        # Distance d-axis
        distot = 0.0
        d = [distot]
        for xy in range(len(xys)-1):
            distot += np.sqrt(np.power(xys[xy+1][0]-xys[xy][0], 2) +\
                              np.power(xys[xy+1][1]-xys[xy][1], 2))
            d.append(distot)
        # ~~> Draw/Dump data
        return ('Distance (m)', d), [('v-section', vars[1],
                                      self.tags['times'][t], zpo, data)]

    def castVMeshAtPolyline(self, what_time, what_points):

        # what_points: could be list delimited by ';', of:
        #    + points (x;y),
        #    + 2D points (x;y) bundled within (x;y)#n or (x;y)@d#n, delimited by
        #      ';'
        #      where n is a plan number and d is depth from that plane (or the
        #      surface by default)
        xyo = []
        zpo = []
        for xyi, zpi in parseArrayPoint(what_points, self.NPLAN):
            if xyi == []:
                raise Exception('... I could not find anything to extract in "{}" as support for '
                                'the cross section.'.format(what_points["extract"].strip()))
            if type(xyi) == type(()):
                xyo.append(xyi)
            else:
                xyo.append((self.MESHX[xyi], self.MESHY[xyi]))
            for p in zpi:                       # /!\ common deinition of plans
                # /!\ only allowing plans for now
                if p not in zpo: zpo.append(p)

        # ~~> Extract horizontal cross MESHX
        xys, support2d = sliceMesh(xyo, self.IKLE2, self.MESHX, self.MESHY,
                                   self.tree)
        support3d = []
        for s2d in support2d:
            # common vertical definition to all points
            support3d.append((s2d, zpo))
        # Distance d-axis
        distot = 0.0
        d = [distot]
        for xy in range(len(xys)-1):
            distot += np.sqrt(np.power(xys[xy+1][0]-xys[xy][0], 2) + \
                np.power(xys[xy+1][1]-xys[xy][1], 2))
            d.append(distot)
        MESHX = np.repeat(d, len(zpo))

        # ~~>  Extract MESHZ for more than one time frame
        varz = subsetVariablesSLF('z', self.VARNAMES)
        t = what_time_slf(what_time, self.tags['cores'])
        MESHZ = np.ravel(getValuePolylineSLF(self.file, self.tags, t, support3d,
                                             self.NVAR, self.NPOIN3, self.NPLAN,
                                             varz)[0][0].T)

        # ~~>  Connect with IKLE, keeping quads
        IKLE = []
        for j in range(len(d)-1):
            for i in range(len(zpo)-1):
                IKLE.append([i+j*len(zpo), i+(j+1)*len(zpo), i+1+(j+1)*len(zpo),
                             i+1+j*len(zpo)])
        IKLE = np.array(IKLE)

        return IKLE, MESHX, MESHZ, support3d

    def castVMeshAtPolyline_Plane(self, what_time, what_points):

        # what_points: could be list delimited by ';', of:
        #    + points (x;y),
        #    + 2D points (x;y) bundled within (x;y)#n or (x;y)@d#n, delimited by
        #      ';'
        #      where n is a plan number and d is depth from that plane (or the
        #      surface by default)
        xyo = []
        zpo = []
        for xyi, zpi in parseArrayPoint(what_points, self.NPLAN):
            if xyi == []:
                raise Exception('... I could not find anything to extract in "{}" as'
                                'support for the cross section.'.format(what_points["extract"].strip()))
            if type(xyi) == type(()):
                xyo.append(xyi)
            else:
                xyo.append((self.MESHX[xyi], self.MESHY[xyi]))
            for p in zpi:             # /!\ common deinition of plans
                if p not in zpo:
                    zpo.append(p)     # /!\ only allowing plans for now

        # ~~> Extract horizontal cross MESHX
        xys, support2d = sliceMesh(xyo, self.IKLE2, self.MESHX, self.MESHY,
                                   self.tree)
        support3d = []
        for s2d in support2d:
            # common vertical definition to all points
            support3d.append((s2d, zpo))

        # Distance d-axis
        distot = 0.0
        d = [distot]
        for xy in range(len(xys)-1):
            distot += np.sqrt(np.power(xys[xy+1][0]-xys[xy][0], 2) + \
                np.power(xys[xy+1][1]-xys[xy][1], 2))
            d.append(distot)

        newx = []
        newy = []
        for xy in range(len(xys)):
            newx.append(xys[xy][0])
            newy.append(xys[xy][1])

        MESHX = np.repeat(newx, len(zpo))
        MESHY = np.repeat(newy, len(zpo))

        # ~~>  Extract MESHZ for more than one time frame
        varz = subsetVariablesSLF('z', self.VARNAMES)
        t = what_time_slf(what_time, self.tags['cores'])
        MESHZ = np.ravel(getValuePolylineSLF(self.file, self.tags, t, support3d,
                                             self.NVAR, self.NPOIN3, self.NPLAN,
                                             varz)[0][0].T)

        # ~~>  Connect with IKLE, keeping quads
        IKLE = []
        for j in range(len(d)-1):
            for i in range(len(zpo)-1):
                IKLE.append([i+j*len(zpo), i+(j+1)*len(zpo), i+1+(j+1)*len(zpo),
                             i+1+j*len(zpo)])
        IKLE = np.array(IKLE)

        return IKLE, MESHX, MESHY, MESHZ, support3d

    def castHMeshAtLevels(self, what_points):

        # what_points: could be list delimited by ';', of:
        #    + empty spatial location [],
        #    + bundled within []#n or []@d#n, delimited by ';'
        #      where n is a plan number and d is depth from that plane (or the
        #      surface by default)
        xyo = []
        zpo = []
        for xyi, zpi in parseArrayPoint(what_points, self.NPLAN):
            for p in zpi:                      # /!\ common definition of plans
                # /!\ only allowing plans for now
                if p not in zpo: zpo.append(p)

        return self.IKLE2, self.MESHX, self.MESHY, zpo

    def castVMeshAtLevels(self, what_time, what_points):

        t = what_time_slf(what_time, self.tags['cores'])
        zpo = self.castHMeshAtLevels(what_points)[3]
        # what_vars: is set here for Z
        vars = []
        for vname in self.VARNAMES:
            if 'ELEVATION' in vname:
                vars = subsetVariablesSLF('ELEVATION', self.VARNAMES)
            if 'COTE Z' in vname:
                vars = subsetVariablesSLF('COTE Z', self.VARNAMES)
            if 'WATER DEPTH' in vname:
                vars = subsetVariablesSLF('WATER DEPTH', self.VARNAMES)
            if 'HAUTEUR D\'EAU' in vname:
                vars = subsetVariablesSLF('HAUTEUR D\'EAU', self.VARNAMES)
            if 'FREE SURFACE' in vname:
                vars = subsetVariablesSLF('FREE SURFACE', self.VARNAMES)
            if 'SURFACE LIBRE' in vname:
                vars = subsetVariablesSLF('SURFACE LIBRE', self.VARNAMES)
        if vars == []:
            raise Exception('... Could not find [\'ELEVATION\'] or [\'COTE Z\'] in {} \n   '
                            '+> Your file may not be a 3D file (?)'.format(repr(self.VARNAMES)))
        return self.IKLE3, self.MESHX, self.MESHY,\
                 getValuePolyplanSLF(self.file, self.tags, t, zpo, self.NVAR,
                                     self.NPOIN3, self.NPLAN, vars)[0][0]

    def castHValueAtLevels(self, what_vars, what_time, what_points):

        t = what_time_slf(what_time, self.tags['cores'])
        # what_vars: list of pairs variables:support2d delimited by ';'
        vars = subsetVariablesSLF(what_vars, self.VARNAMES)
        # what_points: could be list delimited by ';', of:
        #    + points (x;y),
        #    + 2D points (x;y) bundled within (x;y)#n or (x;y)@d#n, delimited by
        #    ';'
        #      where n is a plan number and d is depth from that plane (or the
        #      surface by default)
        xyo = []
        zpo = []
        for xyi, zpi in parseArrayPoint(what_points, self.NPLAN):
            if xyi == [] or type(xyi) == type(()):
                xyo.append(xyi)
            else:
                xyo.append((self.MESHX[xyi], self.MESHY[xyi]))
            for p in zpi:             # /!\ common deinition of plans
                if p not in zpo:
                    zpo.append(p)     # /!\ only allowing plans for now
        if len(zpo) != 1:
            print('... the vertical definition should only have one plan in '\
                'this case. It is: '+repr(what_points)+\
                '. I will assume you wish to plot the higher plane.')
        # could be more than one variables including v,
        # but only one time frame t and one plan
        data = getValuePolyplanSLF(self.file, self.tags, t, zpo, self.NVAR,
                                   self.NPOIN3, self.NPLAN, vars)
        VARSORS = []
        for ivar in range(len(data)):
            VARSORS.append(data[ivar][0][0]) # TODO: give me more time

        return VARSORS

    def castValues(self, what_vars, what_time):

        ftype, fsize = self.file['float']
        # /!\ For the moment, only one frame at a time
        ts = what_time_slf(what_time, self.tags['cores'])
        # what_vars: list of pairs variables:support2d delimited by ';'
        varsIndexes, varsName = subsetVariablesSLF(what_vars, self.VARNAMES)
        if fsize == 4:
            VARSORS = np.zeros((len(ts), len(varsIndexes), self.NPOIN3),
                               dtype=np.float32)
        else:
            VARSORS = np.zeros((len(ts), len(varsIndexes), self.NPOIN3),
                               dtype=np.float64)
        for it in range(len(ts)):
            VARSORS[it] = self.getVariablesAt(ts[it], varsIndexes)
        return VARSORS
