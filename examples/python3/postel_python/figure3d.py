#!/usr/bin/env python3
"""
@brief Example of a simple 2d plot

deco = {'cmap'        : custom xml color map
        'plot_xlabel' : xlabel name
        'plot_ylabel' : ylabel name
"""

import sys
try:
    import mayavi
except ImportError:
    print("doing nothing mayavi unavailable")
    sys.exit(0)
from postel.mtlplots.figure_3d import Figure3D
from postel.caster import Caster
from os import path, environ

def main():
    """ Main function """
    file_name = 'Rainbow2.xml'
    xml_name = path.join(environ["HOMETEL"], 'scripts', 'python3', 'postel',
                         'color_maps_xml', file_name)

    deco_fig = {'cmap' : xml_name,
                'label_x' : 'x-axis (m)',
                'label_y' : 'y-axis (m)',
                'fontsize_x': '18',
                'fontsize_y': '18',
                'fontsize_xticks':'16',
                'fontsize_yticks':'16',
                'levels':'np.arange(2,3.4,0.01)',
                'colorbar':'True'}

    caster = Caster({'object': {}, 'obdata': {}})
    draw3d = {'title':'openTELEMAC',
              'type':'SELAFIN',
              'deco':{}}

    file_name = 'r3d_gouttedo.slf'

    figure3d = Figure3D(caster, draw3d)
    figure3d.add(draw3d['type'],
                 {'file':file_name,
                  'type': '3d:3d-view',
                  'xref': 'toto',
                  'deco':{},
                  'extract':"(0;0)(20;20)",
                  'sample':"",
                  'time':"[-1]",
                  'vars': 'ELEVATION:map'})

    #figure3d.show()

if __name__ == "__main__":
    main()
