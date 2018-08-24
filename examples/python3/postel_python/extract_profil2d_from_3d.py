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
from postel.mtlplots.figure_2d import Figure2D
from postel.mtlplots.figure_3d import Figure3D
from postel.caster import Caster
from os import path, environ

def main():
    """ Main funcion """
    color_bar_name = 'Rainbow2.xml'
    xml_name = path.join(environ["HOMETEL"], 'scripts', 'python3', 'postel',
                         'color_maps_xml', color_bar_name)

    deco_figp = {'cmap' : xml_name,
                 'label_x' : 'x-axis (m)',
                 'label_y' : 'y-axis (m)',
                 'fontsize_x': '18',
                 'fontsize_y': '18',
                 'fontsize_xticks':'16',
                 'fontsize_yticks':'16',
                 'levels':'np.arange(2.2,5,0.005)',
                 'colorbar':'True'}

    caster = Caster({'object': {}, 'obdata': {}})
    draw2dp = {'title':'openTELEMAC',
               'type':'SELAFIN',
               'deco':{'roi':"[(0;0)(20;20.0)]"}}
    file_name = 'r3d_gouttedo.slf'

    figure2d_p_section = Figure2D(caster, draw2dp)
    figure2d_p_section.add(draw2dp['type'],
                           {'file':file_name,
                            'type': '2d:p-section',
                            'xref': 'toto',
                            'deco':deco_figp,
                            'extract':"[]#[-1]",
                            'sample':"",
                            'time':"[0]",
                            'vars': 'ELEVATION:map'})

    figure2d_p_section.add(draw2dp['type'],
                           {'file':file_name,
                            'type': '2d:p-section',
                            'xref': 'toto',
                            'deco':deco_figp,
                            'extract':"[]#[-1]",
                            'sample':"",
                            'time':"[0]",
                            'vars': 'ELEVATION:mesh'})
    figure2d_p_section.show()

    draw2dv = {'title':'openTELEMAC',
               'type':'SELAFIN',
               'deco':{'roi':"[(0;0)(20;5.0)]"}}
    deco_figv = {'cmap' : xml_name,
                 'label_x' : 'x-axis (m)',
                 'label_y' : 'z-axis (m)',
                 'fontsize_x': '18',
                 'fontsize_y': '18',
                 'fontsize_xticks':'16',
                 'fontsize_yticks':'16',
                 'levels':'np.arange(0, 5.5, 0.005)',
                 'colorbar':'True'}

    figure2d_v_section = Figure2D(caster, draw2dv)
    figure2d_v_section.add(draw2dv['type'],
                           {'file':file_name,
                            'type': '2d:v-section',
                            'xref': 'toto',
                            'deco':deco_figv,
                            'extract':"(0;10)(20;10)",
                            'sample':"",
                            'time':"[0]",
                            'vars': 'ELEVATION:mesh'})

    figure2d_v_section.add(draw2dv['type'],
                           {'file':file_name,
                            'type': '2d:v-section',
                            'xref': 'toto',
                            'deco':deco_figv,
                            'extract':"(0;10)(20;10)",
                            'sample':"",
                            'time':"[0]",
                            'vars': 'ELEVATION:map'})

    figure2d_v_section.show()

if __name__ == "__main__":
    main()
