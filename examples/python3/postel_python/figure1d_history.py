#!/usr/bin/env python3
"""
@brief Example of a simple 1d plot

Plots the water depth history at the points
(10, 10) and (19, 10) on the same plot for a
2D gouttedo result.

"""
from postel.mtlplots.figure_1d import Figure1D
from postel.caster import Caster

def main():
    """ Main function """
    deco_fig = {'label_x' : 'time (s)',
                'label_y' : 'water depth (m)'
               }

    caster = Caster({'object': {}, 'obdata': {}})
    draw1d = {'title':'openTELEMAC',
              'type':'SELAFIN',
              'deco':{}}
    file_name = 'r2d_gouttedo_v1p0.slf'
    figure_name = './figure1d_history.png'

    figure1d = Figure1D(caster, draw1d)
    figure1d.add(draw1d['type'],
                 {'file':file_name,
                  'type': '1d:history',
                  'xref': 'toto',
                  'deco':deco_fig,
                  'extract':"(10;10)(19;10)",
                  'time':"[0:-1]",
                  'vars': 'water depth:time'})

    figure1d.save(figure_name)

if __name__ == '__main__':
    main()
