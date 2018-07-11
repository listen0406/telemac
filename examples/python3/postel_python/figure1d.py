"""
@brief Example of a simple 1d plot

Plots the water depth history at the points
(10, 10) and (19, 10) on the same plot for a
2D gouttedo result.

"""
from os import getcwd,sep
from postel.mtlplots.figure_1d import Figure1D
from postel.mtlplots.dumper_1d import Dumper1D
from postel.caster import Caster

decoFig ={'label_x' : 'time (s)',
          'label_y' : 'water depth (m)'
         }

caster = Caster({'object': {}, 'obdata': {}})
draw1d = { 'title':'openTELEMAC','type':'SELAFIN','deco':{}}
file_name = getcwd()+sep+'r2d_gouttedo_v1p0.slf'
figure_name = getcwd()+sep+'figure1d.png'

figure1d = Figure1D(caster,draw1d)
figure1d.add( draw1d['type'], { 'file':file_name, 'type': '1d:history','xref': 'toto','deco':decoFig,
                              'extract':"(10;10)(19;10)",
                              'time':"[0:-1]",'vars': 'water depth:time' })

figure1d.save(figure_name)
