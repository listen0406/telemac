r"""@author TELEMAC-MASCARET Consortium

    @brief
    Tools for handling boundary conditions files
"""

from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import numpy as np

from utils.files import getFileContent, putFileContent

class CONLIM(object):
    """ Boundary conditions class """

    def __init__(self, fileName):
        """
        @brief Initializes the CONLIM object

        @param fileName (string): name of the boundary conditions file

        @return None
        """

        self.fileName = fileName
        # ~~> Columns of integers and floats
        DTYPE = np.dtype = [('lih', '<i4'), ('liu', '<i4'), ('liv', '<i4'),
                            ('h', '<f4'), ('u', '<f4'), ('v', '<f4'),
                            ('au', '<f4'), ('lit', '<i4'), ('t', '<f4'),
                            ('at', '<f4'), ('bt', '<f4'), ('n', '<i4'),
                            ('c', '<i4')]

        if fileName != '':
            # ~~> Number of boundary points ( tuple() necessary for dtype
            # parsing )
            core = [tuple(c.strip().split()[0:13]) \
                         for c in getFileContent(fileName)]
            self.NPTFR = len(core)
            self.BOR = np.array(core, DTYPE)
            # ~~> Dictionary of KFRGL
            self.KFRGL = dict(zip(self.BOR['n']-1, range(self.NPTFR)))

            # ~~> Filtering indices
            self.INDEX = np.array(range(self.NPTFR), dtype=np.int)

    def setNUMLIQ(self, closedContours):
        """
        @brief Sets the number of liquid boundaries

        @param closedContours (list): list of closed contours

        @return None
        """

        # ~~> Part linkages
        self.NPTIR = {}
        self.IFAPAR = {}

        # ~~> Extra columns
        DTYPE = np.dtype = [('is', '<i4'), ('xs', '<f4'),
                            ('ys', '<f4'), ('lq', '<i4')]
        core = [tuple(' 0 0.0 0.0 0'.split()) for _ in range(self.NPTFR)]
        self.POR = np.array(core, DTYPE)

        # ~~> Initiates NUMLIQ
        solids = self.BOR['lih'] == 2
        self.NFRLIQ = 0 # liquid boundary numbers start at 1

        # ~~> Finds TELEMAC's south-east corner

        # ~~> Counts NUMLIQ
        # for the domain boundary and eavery islands
        for contour in closedContours:
            # ~~> look for a solid point
            inode = 0
            while not solids[self.KFRGL[contour[inode]]] and \
                  inode < len(contour):
                inode += 1
            if inode == len(contour): # No solid boundary found in contour
                self.NFRLIQ += 1
                for i in contour:
                    self.POR['lq'][self.KFRGL[i]] = self.NFRLIQ
                continue # go to next contour
            # ~~> list all liquid boundaries on contour
            wassolid = True
            for i in contour: # this makes sure you go around contour only once
                isolid = self.KFRGL[contour[inode%len(contour)]]
                if not solids[isolid]:
                    if wassolid:
                        self.NFRLIQ += 1
                        wassolid = False
                    self.POR['lq'][isolid] = self.NFRLIQ
                else:
                    wassolid = True
                inode += 1

        return

    def putContent(self, fileName):
        """
        @brief Writes the liquid boundaries file

        @param fileName (string): name of the liquid boundaries file
        """

        # standard part of the CONLIM
        core = []
        for ifr in range(self.NPTFR):
            if self.INDEX[ifr] != 0:
                c = (' '.join(['{0[' + repr(i) + ']}' \
                            for i in range(len(self.BOR[ifr]))]))\
                     .format(self.BOR[ifr])
                if self.NPTIR != {} and self.IFAPAR != {}:
                    c += ' '+repr(self.POR[ifr][0])
                    c += ' '+repr(float(self.POR[ifr][1]))
                    c += ' '+repr(float(self.POR[ifr][2]))
                    c += ' '+repr(self.POR[ifr][3])
                core.append(c)

        if self.NPTIR != {} and self.IFAPAR != {}:
            # parrallel part 1 of the CONLIM -- format with i7 /!\
            ntr = self.NPTIR.keys()
            ntr.sort()
            core.append(str(len(ntr)))
            for itr in ntr:
                c = self.NPTIR[itr]
                c.sort()
                c.extend([-1, -1, -1, -1, -1, -1, -1, -1, -1, -1])
                s = repr(itr+1).rjust(7) + ' ' + \
                    repr(c[0]).rjust(7) + ' ' + repr(c[1]).rjust(7) + ' ' + \
                    repr(c[2]).rjust(7) + ' ' + repr(c[3]).rjust(7) + ' ' + \
                    repr(c[4]).rjust(7) + ' ' + repr(c[5]).rjust(7) + ' ' + \
                    repr(c[6]).rjust(7) + ' ' + repr(c[7]).rjust(7) + ' ' + \
                    repr(c[8]).rjust(7)
                core.append(s)
        # parrallel part 2 of the CONLIM -- format with i9 /!\
            ntr = self.IFAPAR.keys()
            ntr.sort()
            core.append(str(len(ntr)))
            for itr in ntr:
                c = self.IFAPAR[itr]
                s = repr(itr+1).rjust(9) + ' ' + \
                    repr(c[1]).rjust(9) + ' ' + repr(c[3]).rjust(9) + ' ' +\
                    repr(c[5]).rjust(9) + ' ' + repr(c[0]+1).rjust(9) + ' ' + \
                    repr(c[2]+1).rjust(9) + ' ' + repr(c[4]+1).rjust(9)
                core.append(s)

        core.append("")
        putFileContent(fileName, core)

