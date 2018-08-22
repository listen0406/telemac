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
# ~~> dependencies towards other pytel scripts
sys.path.append(path.join(path.dirname(sys.argv[0]), '..'))
# ~~> dependencies towards other modules
# ~~> dependencies towards other modules
from formats.parser_kenue import InS
from formats import shapefile
# _____                   __________________________________________
# ____/ Global Variables /_________________________________________/
#

# _____                  ___________________________________________
# ____/ Primary Classes /__________________________________________/
#

class Ins2shp(InS):

    def __init__(self, file_name):
        InS.__init__(self, file_name)

    def put_content(self, file_name):
        f = shapefile.Writer()
        f.field('id', 'C', '40')
        i = 0                     # attributes starts at one
        for poly in self.poly:
            if self.type[i] == 1:
                f.poly(shapeType=5, parts=[poly])
            else:
                f.poly(shapeType=3, parts=[poly])
            atrs = []
            for k in self.atrbut:
                atrs.append(self.atrbut[k][i])
            f.record(*atrs)
            i += 1
        f.save(path.basename(path.splitext(file_name)[0]))
        return

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban"
__date__ = "$13-Jan-2012 08:51:29$"
def kenue2shp(ins_files):
    """
    """
    for ins_file in ins_files:

        ins_file = path.realpath(ins_file)
        print('\n\nSmoothing ' + path.basename(ins_file) + ' within ' + \
                path.dirname(ins_file) + '\n'+'~'*72+'\n')
        ins = Ins2shp(ins_file)

        ins.put_content(ins_file)

def kenue2shp_parser(parser):

    parser.add_argument("args", nargs="+")

    return parser
