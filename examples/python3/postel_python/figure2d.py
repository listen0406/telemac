#!/usr/bin/env python3
"""
@brief Example of a simple 2d plot

deco = {'cmap'        : custom xml color map
        'plot_xlabel' : xlabel name
        'plot_ylabel' : ylabel name
"""

from postel.mtlplots.figure_2d import Figure2D
from postel.caster import Caster
from os import path, environ

def main():
    """ Main function """
    deco_name = 'Rainbow2.xml'
    xml_name = path.join(environ["HOMETEL"], 'scripts', 'python3', 'postel',
                         'color_maps_xml', deco_name)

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
    draw2d_l = {'title':'openTELEMAC',
                'type':'SELAFIN',
                'deco':{'roi':"[(0;0)(20;20)]"}}

    file_name = 'r2d_gouttedo_v1p0.slf'
    figure_name = './figure2d.png'

    figure2d = Figure2D(caster, draw2d_l)
    figure2d.add(draw2d_l['type'],
                 {'file':file_name,
                  'type': '2d:p-section',
                  'xref': 'toto',
                  'deco':deco_fig,
                  'extract':"(0;0)(20;20)",
                  'sample':"",
                  'time':"[-1]",
                  'vars': 'water depth:map'})

    figure2d.add(draw2d_l['type'],
                 {'file':file_name,
                  'type': '2d:p-section',
                  'xref': 'toto',
                  'deco':deco_fig,
                  'extract':"(0;0)(20;20)",
                  'sample':"",
                  'time':"[-1]",
                  'vars': 'water depth:mesh'})

    figure2d.save(figure_name)

if __name__ == "__main__":
    main()
