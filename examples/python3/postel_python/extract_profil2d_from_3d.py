"""
@brief Example of a simple 2d plot

deco = {'cmap'        : custom xml color map
        'plot_xlabel' : xlabel name
        'plot_ylabel' : ylabel name
"""

from postel.mtlplots.figure_3d import Figure3D
from postel.mtlplots.dumper_3d import Dumper3D
from postel.mtlplots.figure_2d import Figure2D
from postel.mtlplots.dumper_2d import Dumper2D
from postel.caster import Caster
from utils.parserStrings import parseArrayFrame,parseArrayPoint
import matplotlib.pyplot as plt
import matplotlib.colors as mplc
from postel.mtlplots.get_colour_map import get_colour_map
from os import path,getcwd,sep

color_bar_name= 'Rainbow2.xml'
xml_name= path.join(getcwd(),'..','..','..','scripts','python3','postel','color_maps_xml',color_bar_name)

decoFigp ={'cmap' : xml_name,
          'label_x' : 'x-axis (m)',
          'label_y' : 'y-axis (m)',
          'fontsize_x': '18',
          'fontsize_y': '18',
          'fontsize_xticks':'16',
          'fontsize_yticks':'16',
          'levels':'np.arange(2.2,5,0.005)',
          'colorbar':'True'}

caster = Caster({'object': {}, 'obdata': {}})
draw2dp = { 'title':'openTELEMAC','type':'SELAFIN','deco':{'roi':"[(0;0)(20;20.0)]"}}
file_name = getcwd()+sep+'r3d_gouttedo.slf'

figure2d_p_section = Figure2D(caster,draw2dp)
figure2d_p_section.add(draw2dp['type'], {'file':file_name, 'type': '2d:p-section',
                                         'xref': 'toto','deco':decoFigp,'extract':"[]#[-1]",
                                         'sample':"",
                                         'time':"[0]",'vars': 'ELEVATION:map'})

figure2d_p_section.add(draw2dp['type'], {'file':file_name, 'type': '2d:p-section',
                                         'xref': 'toto','deco':decoFigp,'extract':"[]#[-1]",
                                         'sample':"",
                                         'time':"[0]",'vars': 'ELEVATION:mesh'})
figure2d_p_section.show()

draw2dv = { 'title':'openTELEMAC','type':'SELAFIN','deco':{'roi':"[(0;0)(20;5.0)]"}}
decoFigv ={'cmap' : xml_name,
           'label_x' : 'x-axis (m)',
           'label_y' : 'z-axis (m)',
           'fontsize_x': '18',
           'fontsize_y': '18',
           'fontsize_xticks':'16',
           'fontsize_yticks':'16',
           'levels':'np.arange(0,5.5,0.005)',
           'colorbar':'True'}

figure2d_v_section = Figure2D(caster,draw2dv)
figure2d_v_section.add(draw2dv['type'], { 'file':file_name, 'type': '2d:v-section','xref': 'toto','deco':decoFigv,
                       'extract':"(0;10)(20;10)",'sample':"",
                       'time':"[0]",'vars': 'ELEVATION:mesh'})

figure2d_v_section.add(draw2dv['type'], { 'file':file_name, 'type': '2d:v-section','xref': 'toto','deco':decoFigv,
                       'extract':"(0;10)(20;10)",'sample':"",
                       'time':"[0]",'vars': 'ELEVATION:map'})

figure2d_v_section.show()
