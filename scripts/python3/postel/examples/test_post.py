from postel.mtlplots.figure_2d import Figure2D
from postel.mtlplots.dumper_2d import Dumper2D
from postel.mtlplots.figure_1d import Figure1D
from postel.mtlplots.dumper_1d import Dumper1D
from postel.caster import Caster
from utils.parserStrings import parseArrayFrame,parseArrayPoint
import matplotlib.pyplot as plt

deco = {
   'title': 'OpenTELEMAC',
   'dpi': 100,
   'grid': True,
   'crax.xlim': 0.02,
   'crax.ylim': 0.02,
   '1d-line-colours':[],
   '1d-line-symbols':[],
   'contour.levels' : '12',
   'contour.major.style' : 'solid',
   'contour.minor.style' : 'dashed',
   'contour.major.color' : 'black',
   'contour.minor.color' : 'gray',
   }

caster = Caster({'object': {}, 'obdata': {}})
#draw = { 'title':'openTELEMAC','type':'SELAFIN','deco':{}}
draw = { 'title':'openTELEMAC','type':'SELAFIN','deco':{},'roi':"[(0;0)(20;20)]"}
figure1d = Figure1D(caster,draw)

file_name = '/home/H23973/Bureau/r2d_gouttedo_v1p0.slf'
                    
figure1d.add( draw['type'], { 'file':file_name, 'type': '1d:history','xref': 'toto','deco':{},
                              'extract':"(10;10)(19;10)",
                              'time':"[0:-1]",'vars': 'water depth:time' })

figure1d.show()

figure2d = Figure2D(caster,draw)
figure2d.add( draw['type'], { 'file':file_name, 'type': '2d:map','xref': 'toto',
                              'time':"[-1]",'vars': 'water depth:map' })
figure2d.show()
