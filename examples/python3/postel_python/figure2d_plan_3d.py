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
    file_name = 'Rainbow2.xml'
    xml_name = path.join(environ["HOMETEL"], 'scripts', 'python3', 'postel',
                         'color_maps_xml', file_name)

    deco_fig = {'cmap' : xml_name,
                'graph_title':'Surface level at initial time',
                'fontsize_title':'16',
                'label_x' : 'x-axis (m)',
                'label_y' : 'y-axis (m)',
                'label_z' : 'z-axis (m)',
                'fontsize_x': '18',
                'fontsize_y': '18',
                'fontsize_z': '18',
                'fontsize_xticks':'16',
                'fontsize_yticks':'16',
                'fontsize_zticks':'16',
                'levels':'np.arange(2.0,5.0,0.001)',
                'colorbar':'True',
                'aspect':'equal',
                'project':"['z']",
                'zlim':'(0., 5.)'}

    caster = Caster({'object': {}, 'obdata': {}})
    draw2d_l = {'title':'openTELEMAC',
                'type':'SELAFIN',
                'deco':{'projection':'3d'}}

    file_name = 'r2d_gouttedo_v1p0.slf'
    fig_name = './figure2d_plan3d.png'

    figure2d = Figure2D(caster, draw2d_l)
    figure2d.add(draw2d_l['type'],
                 {'file':file_name,
                  'type': '2d:p-section',
                  'xref': 'toto',
                  'deco':deco_fig,
                  'extract':"(0;0)(20;20)",
                  'sample':"",
                  'time':"[0]",
                  'vars': 'water depth:map3d'})

    figure2d.save(fig_name)

if __name__ == "__main__":
    main()
