r"""@author TELEMAC-MASCARET Consortium

    Conversion of the i2s/i3s => shape files.
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from os import path
from argparse import ArgumentParser, RawDescriptionHelpFormatter
# ~~> dependencies towards other pytel scripts
sys.path.append(path.join(path.dirname(sys.argv[0]), '..'))
# ~~> dependencies towards other modules
# ~~> dependencies towards other modules
from formats.parserKenue import InS
from formats import shapefile
# _____                   __________________________________________
# ____/ Global Variables /_________________________________________/
#

# _____                  ___________________________________________
# ____/ Primary Classes /__________________________________________/
#

class InS2Shp(InS):

    def __init__(self, fileName):
        InS.__init__(self, fileName)

    def putContent(self, fileName):
        f = shapefile.Writer()
        f.field('id', 'C', '40')
        i = 0                     # attributes starts at one
        for poly in self.poly:
            if self.type[i]==1:
                f.poly(shapeType=5, parts=[poly])
            else:
                f.poly(shapeType=3, parts=[poly])
#         if i == 1:
#            for k in self.atrbut:
#               f.field(self.atrbut[k][0], 'C', '40')
            a = []
            for k in self.atrbut:
                a.append(self.atrbut[k][i])
            f.record(*a)
            i += 1
        f.save(path.basename(path.splitext(fileName)[0]))
        return

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban"
__date__ = "$13-Jan-2012 08:51:29$"
def kenue2shp(insFiles):
    """
    """
    for insFile in insFiles:

        insFile = path.realpath(insFile)
        print('\n\nSmoothing ' + path.basename(insFile) + ' within ' + \
                path.dirname(insFile) + '\n'+'~'*72+'\n')
        ins = InS2Shp(insFile)

        ins.putContent(insFile)

def kenue2shp_parser(parser):

    parser.add_argument("args", nargs="+")

    return parser
