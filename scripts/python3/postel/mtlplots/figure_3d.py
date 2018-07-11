r"""@author TELEMAC-MASCARET Consortium
    @brief
"""
from __future__ import print_function
import sys
from copy import deepcopy
from os import path, stat, mkdir
from postel.caster import Caster
from postel.mtlplots.myplot3d import map_deco_default, deco
from postel.mtlplots.myplot3d import DECO_DEFAULT
from postel.mtlplots.myplot3d import draw_coloured_tri_maps
from postel.mtlplots.myplot3d import draw_coloured_tri_vects
from postel.mtlplots.myplot3d import draw_coloured_tri_maps_plane
from postel.mtlplots.myplot2d import draw_mesh_2d_elements
import numpy as np

try:
    from mayavi import mlab
    from tvtk.api import tvtk
    from mayavi.scripts import mayavi2
    from mayavi.sources.vtk_data_source import VTKDataSource
    MAYAVI_AVAIL = True
except ImportError:
    MAYAVI_AVAIL = False

#@mlab.show

def nothing():
    return

class Figure3D(Caster):
    """
    @brief Plot 3D matplotlib figure
    @param Caster:
    """
    def __init__(self, caster, plot):
        Caster.__init__(self, {'object': caster.object,
                               'obdata': caster.obdata})
        # ~~~ figure decoration ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        self.mpar, self.upar = map_deco_default(plot['deco'], DECO_DEFAULT)
        # ~~~ create figure ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        fig = mlab.figure(bgcolor=(1, 1, 1))

        mlab.options.offscreen = True
        self.plt = mlab
        self.fig = fig

    def add(self, typl, what):
        """
        Add a curve in a graph
        @param typl:
        @param what:
        @return:
        """
        Caster.add(self, typl, what)
        if 'SELAFIN' in typl.upper() or \
            'slf' in typl.lower():

            if what['type'].split(':')[1] == '3d-view':

                cast = self.get(typl, what)
                elements = cast.support
                VARSORS = cast.values

                # ~~> Loop on variables
                for vtype in what['vars'].split(';'):
                    vtype = vtype.split(':')[1]

                    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                    # ~~> Draw triangles and quads
                    if "mesh" in vtype or "wire" in vtype or "grid" in vtype:
                        pass
                        # ~~> Draw/Dump (works with triangles and quads)
                        #draw_mesh_2d_elements(self.plt, self.ax, self.fig, what['deco'],
                        #                      elements)

                    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                    # ~~> Extract variable data for only one time frame and one plane
                    else:
                        MESHX, MESHY, MESHZ, IKLE3 = elements

                        # ~~> Draw/Dump (multiple options possible)
                        if "map" in vtype or "contour" in vtype:
                            draw_coloured_tri_maps(self.plt, self.fig, what['deco'],
                                                   vtype, (MESHX, MESHY, MESHZ,
                                                   IKLE3,VARSORS[0]))

                        elif "label" in vtype:
                           draw_labeled_tri_contours(self.plt, what['deco'],
                                                  (MESHX, MESHY, IKLE3, VARSORS[0]))

                        elif "arrow" in vtype or "vector" in vtype or \
                              "streamline" in vtype:
                            draw_coloured_tri_vects(self.plt,
                                                    self.fig, what['deco'], vtype,
                                                    (MESHX, MESHY, MESHZ, IKLE3, VARSORS,
                                                     False))

                        elif "angle" in vtype:
                           draw_coloured_tri_vects(self.plt, self.fig, what['deco'],
                                                   vtype, (MESHX, MESHY, VARSORS, True))
                        else:
                           print('... do not know how to draw this SELAFIN type: '\
                                 + vtype)

            else:  # TODO: raise exception
                print('... do not know how to do this type of extraction: ' + \
                        what['type'].split(':')[1])

                # ~~> unkonwn
                # else: # TODO: raise exception
                #   print( '... do not know how to draw from this format: ' + typl )

                # if ('set' in what['deco']):
                #   cb = eval("self.plt."+what['deco']['set']+"()")

    def show(self):
        """
        Show a graphic
        @param fileName:
        @return:
        """
        self.fig.scene.isometric_view()
#        deco(self.plt, self.upar, self.dpar)
        self.plt.show()
        self.plt.close()

    def save(self, fileName):
        """
        Export a graphic in a image
        @param fileName:
        @return:
        """
#        deco(self.plt, self.upar, self.dpar)

        default_view = mlab.view()
        azimuth = default_view[0]
        elevation = default_view[1]
        distance = default_view[2]
        focalpoint = default_view[3]

        if self.upar['azimuth'] != '':
            azimuth = float(self.upar['azimuth'])
        if self.upar['elevation'] != '':
            elevation = float(self.upar['elevation'])
        if self.upar['distance'] != '':
            distance = float(self.upar['distance'])
        if self.upar['focalx'] != '' and self.upar['focaly'] != '' and \
            self.upar['focalz'] != '':
            focalpoint = (float(self.upar['focalx']),
                              float(self.upar['focaly']),
                              float(self.upar['focalz']))

        mlab.view(azimuth=azimuth,
                     elevation=elevation,
                     distance=distance,
                     focalpoint=focalpoint)

        try:
            stat(path.split(fileName)[0])
        except:
            mkdir(path.split(fileName)[0])

        self.plt.savefig(fileName)
        self.plt.close()
