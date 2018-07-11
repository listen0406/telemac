r"""@author TELEMAC-MASCARET Consortium
    @brief
"""
from __future__ import print_function
import sys
from postel.caster import Caster
from postel.mycast import what_vars_slf
from formats.SELAFIN import SELAFIN
import numpy as np

class Dumper2D(Caster):
    """
    @brief
    """
    def __init__(self, caster, dump):
        Caster.__init__(self, {'object': caster.object, 'obdata': caster.obdata})
        self.obtype = dump['saveas']  # the type of file, 'slf' most probably
        self.oudata = None  # the loaded SELAFIN object itself, most probably
        # self.obdump = dumpSELAFIN()

    def add(self, typl, what):
        Caster.add(self, typl, what)

        # ~~> output from for 2D file
        if self.obtype == 'slf':
            # self.obdump.add(self.object[what['file']])
            cast = self.get(typl, what)
            support = cast.support
            values = cast.values
            if len(support) != 3:
                raise Exception('... not enough information to save as 2d variable')
            obj = self.object[what['file']]
            # ~~ SELAFIN header ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if not self.oudata:
                self.oudata = SELAFIN('')
                # create the out header
                self.oudata.TITLE = ''  # TODO: pass it on from what and deco
                self.oudata.NBV1 = 0
                self.oudata.VARNAMES = []
                self.oudata.VARUNITS = []
                self.oudata.IPARAM = obj.IPARAM
                self.oudata.IPARAM[6] = 1  # 3D being forced to 2D
                self.oudata.NDP2 = len(support[2][0])
                if np.all([obj.IKLE2, support[2]]):
                    self.oudata.IKLE2 = support[3]
                    self.oudata.IPOB2 = np.zeros(len(support[0]), dtype=np.int)
                    self.oudata.MESHX = support[0]
                    self.oudata.MESHY = support[1]
                else:
                    self.oudata.IKLE2 = obj.IKLE2
                    self.oudata.IPOB2 = obj.IPOB2  # IPOBO missing from support
                    self.oudata.MESHX = obj.MESHX
                    self.oudata.MESHY = obj.MESHY
                self.oudata.NELEM2 = len(self.oudata.IKLE2)
                self.oudata.NPOIN2 = len(self.oudata.MESHX)
                self.oudata.NELEM3 = self.oudata.NELEM2
                self.oudata.NPOIN3 = self.oudata.NPOIN2
                self.oudata.NDP3 = self.oudata.NDP2
                self.oudata.NPLAN = 1
            vrs, _ = what_vars_slf(what['vars'], obj.VARNAMES)
            self.oudata.NBV1 = self.oudata.NBV1 + len(vrs[0])
            self.oudata.NBV2 = 0
            self.oudata.NVAR = self.oudata.NBV1 + self.oudata.NBV2
            self.oudata.CLDNAMES = []
            self.oudata.CLDUNITS = []
            self.oudata.VARINDEX = range(self.oudata.NVAR)
            for ivar, ival in zip(vrs[0], range(len(vrs[0]))):
                self.oudata.VARNAMES.append(obj.VARNAMES[ivar])
                self.oudata.VARUNITS.append(obj.VARUNITS[ivar])
                self.obdata.update({obj.VARNAMES[ivar]: [values[ival]]})
            if max(self.oudata.IPARAM[9], obj.IPARAM[9]) > 0:
                if self.oudata.DATETIME != obj.DATETIME:
                    self.oudata.IPARAM[9] = 0
            if self.oudata.NELEM2 != obj.NELEM2 or \
                self.oudata.NPOIN2 != obj.NPOIN2:
                raise Exception('... mismatch between the 2D sizes of layers of a '
                                'same save2d object ')
            self.oudata.IKLE3 = self.oudata.IKLE2
            self.oudata.IPOB3 = self.oudata.IPOB2

        # ~~> unkonwn
        else:  
            raise Exception('... do not know how to write to this format: '
                            '{}'.format(self.obtype))

    def save(self, file_name):
        """
        @brief Save into a file
        @param file_name: file to save the dump into
        """
        # gather common information for the final header
        if self.obtype == 'slf':
            self.oudata.fole = {}
            self.oudata.fole.update({'name':file_name})
            # "<" means little-endian, ">" means big-endian
            self.oudata.fole.update({'endian':">"})
            self.oudata.fole.update({'float':('f', 4)})  # 'f' size 4, 'd' = size 8
            self.oudata.fole.update({'hook': open(file_name, 'wb')})
            self.oudata.appendHeaderSLF()
            self.oudata.appendCoreTimeSLF(0.0)  # TODO: recover track of time
            for ivar in self.oudata.VARNAMES:
                self.oudata.appendCoreVarsSLF(self.obdata[ivar])
            self.oudata.fole['hook'].close()

        # ~~> unkonwn
        else:  # TODO: raise exception
            raise Exception('... do not know how to write to this format: '
                            '{}'.format(self.obtype))
