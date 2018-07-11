"""
@brief Example of a simple 2d plot

deco = {'cmap'        : custom xml color map
        'plot_xlabel' : xlabel name
        'plot_ylabel' : ylabel name
"""

from postel.mtlplots.figure_2d import Figure2D
from postel.mtlplots.dumper_2d import Dumper2D
from postel.caster import Caster
import matplotlib.pyplot as plt
import matplotlib.colors as mplc
from postel.mtlplots.get_colour_map import get_colour_map
from os import path,getcwd,sep

deco_name= 'Rainbow2.xml'
xml_name= path.join(getcwd(),'..','..','..','scripts','python3','postel','color_maps_xml',deco_name)

decoFig ={'cmap' : xml_name,
          'label_x' : 'x-axis (m)',
          'label_y' : 'y-axis (m)',
          'fontsize_x': '18',
          'fontsize_y': '18',
          'fontsize_xticks':'16',
          'fontsize_yticks':'16',
          'levels':'np.arange(2,3.4,0.01)',
          'colorbar':'True'}

caster = Caster({'object': {}, 'obdata': {}})
draw2d_l = { 'title':'openTELEMAC','type':'SELAFIN','deco':{'roi':"[(0;0)(20;20)]"}}

file_name = getcwd()+sep+'r2d_gouttedo_v1p0.slf'
figure_name = getcwd()+sep+'figure2d.png'

figure2d = Figure2D(caster,draw2d_l)
figure2d.add( draw2d_l['type'], { 'file':file_name, 'type': '2d:p-section','xref': 'toto','deco':decoFig,
                                'extract':"(0;0)(20;20)",'sample':"",
                                'time':"[-1]",'vars': 'water depth:map'})

figure2d.add( draw2d_l['type'], { 'file':file_name, 'type': '2d:p-section','xref': 'toto','deco':decoFig,
                                'extract':"(0;0)(20;20)",'sample':"",
                                'time':"[-1]",'vars': 'water depth:mesh' })
figure2d.save(figure_name)
