r"""@author TELEMAC-MASCARET Consortium
    @brief
"""
from __future__ import print_function
import sys
from copy import deepcopy
from os import path, stat, mkdir
from postel.caster import Caster
from postel.mtlplots.title import Title
from postel.mtlplots.axes import Axes
from postel.mtlplots.myplot2d import map_deco_default, DECO_DEFAULT, \
                                     draw_geo, draw_image
from postel.mtlplots.myplot2d import draw_mesh_2d_elements, deco, \
                                     draw_3d_surface
from postel.mtlplots.myplot2d import draw_coloured_tri_maps, \
                                     draw_coloured_tri_vects
from postel.mtlplots.myplot2d import draw_labeled_tri_contours
import numpy as np
import matplotlib as mpl
# Warning the line belows active 3d projection
from mpl_toolkits.mplot3d import Axes3D

try:
    HIDE_DEFAULT = not sys.stderr.isatty()
except AttributeError:
    HIDE_DEFAULT = True  # output does not support isatty()
if HIDE_DEFAULT:
    mpl.use('Agg')  # Use of Agg must be done before importing matplotlib.pyplot
import matplotlib.pyplot as plt

class Figure2D(Caster):
    """
    @brief Class for 2D figure
    """
    def __init__(self, caster, plot):
        Caster.__init__(self, {'object': caster.object,
                               'obdata': caster.obdata})

        myplt = deepcopy(plot)

        # ~~~ special keys ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        for key in ['size', 'roi']:
            if key in myplt.keys():
                myplt['deco'].update({key: plot[key]})
                del myplt[key]

        # ~~~ special case for set ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if 'set' in myplt.keys():
            if 'look' in myplt['deco'].keys():
                for l in myplt['deco']['look']:
                    if 'set' in l:
                        if myplt['set'] not in l['set'].split(';'):
                            l['set'] = myplt['set'] + ';' + l['set']
                    else:
                        l.update({'set': myplt['set']})
            else:
                myplt['deco'].update({'look': [{'set': myplt['set']}]})
            del myplt['set']

        # ~~~ figure decoration ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        self.dpar = {}
        self.mpar, self.upar = map_deco_default(myplt['deco'], DECO_DEFAULT)
        mpl.rcParams.update(self.mpar)

        # ~~> type of plot
        if self.upar['type'] != '':
            if self.upar['type'][1] == 'line' or self.upar['type'][1] == 'rose':
                self.upar['adjustable'] = 'datalim'
            else:
                if 'aspect' not in self.upar.keys():
                    self.upar['aspect'] = 'auto'
        else:
            if 'aspect' not in self.upar.keys():
                self.upar['aspect'] = 'auto'

        # Create the variable for the title
        titre = Title(self.upar, DECO_DEFAULT)
        # create the variable for the axes
        axe = Axes(self.upar)

        # Check if there is a 3d projection
        deco_axe = {}
        if 'projection' in self.upar:
            deco_axe['projection'] = self.upar['projection']
            self.upar.pop('projection', None)

        # ~~~ create figure ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # TODO: do this when you draw
        fig = plt.figure(figsize=self.mpar['figure.figsize'])

        # ~~> add_subplot, or ax definition
        nrows = 1
        ncols = 1
        index = 1
        if 'nrows' in self.upar:
            nrows = int(self.upar['nrows'])
            self.upar.pop('nrows', None)
        if 'ncols' in self.upar:
            ncols = int(self.upar['ncols'])
            self.upar.pop('ncols', None)
        if 'index' in self.upar:
            index = self.upar.index(self.upar['index'])
            self.upar.pop('index', None)
        self.ax = []
        for n in range(nrows):
            for c in range(ncols):
                self.ax.append(fig.add_subplot(nrows, ncols, (ncols * n + 1) + c,
                                               **deco_axe))
            # Add the title in the graph
            titre.set_title(self.ax[-1])
            # change the label of the axe
            axe.set_param(self.ax[-1])

        # fig.add_subplot(nrows, ncols, index, **deco_axe)
        # ax1, = fig.get_axes()
        # fig.add_subplot(111) returns an Axes instance, where we can plot and
        # this is also the reason why we call the variable referring to that
        # instance ax.  This is a common way to add an Axes to a Figure, but
        # add_subplot() does a bit more: it adds a subplot. So far we have only
        # seen a Figure with one Axes instance, so only one area where we can
        # draw, but Matplotlib allows more than one

        # ~~~ figure decoration ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        #      mpl.rcdefaults()


        self.x_ratio = None
        if 'x_ratio' in self.upar and self.upar['x_ratio'] is not None:
            self.x_ratio = float(self.upar['x_ratio'])
        self.y_ratio = None
        if 'y_ratio' in self.upar and self.upar['y_ratio'] is not None:
            self.y_ratio = float(self.upar['y_ratio'])
        # ~~> region of interes and default margins
        self.dpar.update({"roi": [[],
                                  [axe.paramLim['axe.emarge']['val'],
                                   axe.paramLim['axe.nmarge']['val'],
                                   axe.paramLim['axe.wmarge']['val'],
                                   axe.paramLim['axe.smarge']['val'],
                                  ]
                                 ]
                         }
                        )

        self.plt = plt
        self.fig = fig

    def add(self, typl, what):
        """
        Add a curve in a graph
        @param typl:
        @param what:
        @return:
        """
        Caster.add(self, typl, what)

        if len(what['vars'].split(';')) > 1:  # TODO: raise exception
            raise Exception('... do not know support multiple variables anymore: '
                            '{}'.format(what['vars']))
            

        if 'tif' in typl.lower():
            vtype = what['vars'].split(':')[1]
            if "geo" in vtype:
                draw_geo(self.plt, what['file'])
            if "image" in vtype:
                draw_image(self.plt, what['deco'], what['file'])

        elif 'jpg' in typl.lower() or 'gif' in typl.lower() \
                or 'png' in typl.lower() or 'bmp' in typl.lower():
            vtype = what['vars'].split(':')[1]
            if "image" in vtype:
                draw_image(self.plt, what['deco'], what['file'])

        elif what['type'].split(':')[1] == 'v-section':

            cast = self.get(typl, what)
            elements = cast.support
            VARSORS = cast.values
            vtype = what['vars'].split(':')[1]

            if self.x_ratio is not None:
                if isinstance(elements, tuple):
                    elements = list(elements)
                    elements[0] *= self.x_ratio
                    elements = tuple(elements)
                else:
                    elements.T[0] *= self.x_ratio
            if self.y_ratio is not None:
                if isinstance(elements, tuple):
                    elements = list(elements)
                    elements[1] *= self.y_ratio
                    elements = tuple(elements)
                else:
                    elements.T[1] *= self.y_ratio

            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if "mesh" in vtype or "wire" in vtype or "grid" in vtype:
                # ~~> Draw/Dump (works with triangles and quads)
                draw_mesh_2d_elements(self.plt, self.ax, self.fig, what['deco'],
                                      elements)
                x0 = np.ravel(elements.T[0])
                y0 = np.ravel(elements.T[1])
                if self.dpar["roi"][0] == []:
                    self.dpar["roi"][0] = [np.min(x0), np.min(y0), np.max(x0),
                                           np.max(y0)]
                else:
                    self.dpar["roi"][0] = [min(self.dpar["roi"][0][0], np.min(x0)),
                                           min(self.dpar["roi"][0][1], np.min(y0)),
                                           max(self.dpar["roi"][0][2], np.max(x0)),
                                           max(self.dpar["roi"][0][3], np.max(y0))]
                    # TODO: colour the mesh according to cast.values

            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            else:
                MESHX, MESHZ, IKLE3 = elements
                # ~~> Multi-variables calculations
                if len(VARSORS) > 1:
                    if "map" in vtype:
                        VARSORS = [np.sqrt(np.sum(np.power(np.dstack(\
                                  VARSORS[0:3:2])[0], 2), axis=1))]
                # ~~> Draw/Dump (multiple options possible)
                if "map" in vtype:
                    draw_coloured_tri_maps(self.plt, self.ax, self.fig, what['deco'],
                                           (MESHX, MESHZ, IKLE3, VARSORS[0]))
                if "label" in vtype:
                    draw_labeled_tri_contours(self.plt, what['deco'],
                                              (MESHX, MESHZ, IKLE3, VARSORS[0]))
                if "arrow" in vtype or "vector" in vtype:
                    draw_coloured_tri_vects(self.plt, self.ax, self.fig, what['deco'],
                                            (MESHX, MESHZ, VARSORS, False, IKLE3))
                if "angle" in vtype:
                    draw_coloured_tri_vects(self.plt, self.ax, self.fig,
                                            what['deco'],
                                            (MESHX, MESHZ, VARSORS, True,
                                             IKLE3))
                x0 = np.ravel(MESHX[IKLE3])
                y0 = np.ravel(MESHZ[IKLE3])
                if self.dpar["roi"][0] == []:
                    self.dpar["roi"][0] = [np.min(x0), np.min(y0),
                                           np.max(x0), np.max(y0)]
                else:
                    self.dpar["roi"][0] = [min(self.dpar["roi"][0][0], np.min(x0)),
                                           min(self.dpar["roi"][0][1], np.min(y0)),
                                           max(self.dpar["roi"][0][2], np.max(x0)),
                                           max(self.dpar["roi"][0][3], np.max(y0))]


        elif what['type'].split(':')[1] == 'p-section':

            cast = self.get(typl, what)
            elements = cast.support
            VARSORS = cast.values
            vtype = what['vars'].split(':')[1]

            if self.x_ratio is not None:
                if isinstance(elements, tuple):
                    elements = list(elements)
                    elements[0] *= self.x_ratio
                    elements = tuple(elements)
                else:
                    elements.T[0] *= self.x_ratio
            if self.y_ratio is not None:
                if isinstance(elements, tuple):
                    elements = list(elements)
                    elements[1] *= self.y_ratio
                    elements = tuple(elements)
                else:
                    elements.T[1] *= self.y_ratio

            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> Draw triangles and quads
            if "mesh" in vtype or "wire" in vtype or "grid" in vtype:
                # ~~> Draw/Dump (works with triangles and quads)
                draw_mesh_2d_elements(self.plt, self.ax, self.fig, what['deco'],
                                      elements)
                x0 = np.ravel(elements.T[0])
                y0 = np.ravel(elements.T[1])
                if self.dpar["roi"][0] == []:
                    self.dpar["roi"][0] = [np.min(x0), np.min(y0),
                                           np.max(x0), np.max(y0)]
                else:
                    self.dpar["roi"][0] = [min(self.dpar["roi"][0][0], np.min(x0)),
                                           min(self.dpar["roi"][0][1], np.min(y0)),
                                           max(self.dpar["roi"][0][2], np.max(x0)),
                                           max(self.dpar["roi"][0][3], np.max(y0))]
                    # TODO: colour the mesh according to cast.values

            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> Extract variable data for only one time frame and one plane
            else:
                MESHX, MESHY, IKLE3 = elements
                # ~~> Multi-variables calculations
                if len(VARSORS) > 1:
                    if "map" in vtype:
                        VARSORS = [np.sqrt(np.sum(np.power(np.dstack(\
                                                  VARSORS[0:2])[0], 2), axis=1))]
                # ~~> Draw/Dump (multiple options possible)
                if "map3d" in vtype:
                    draw_3d_surface(self.plt, self.ax, self.fig, what['deco'],
                                    (MESHX, MESHY, IKLE3, VARSORS[0]))
                elif "map" in vtype:
                    draw_coloured_tri_maps(self.plt, self.ax, self.fig,
                                           what['deco'],
                                           (MESHX, MESHY, IKLE3, VARSORS[0]))
                elif "label" in vtype:
                    draw_labeled_tri_contours(self.plt, what['deco'],
                                              (MESHX, MESHY, IKLE3, VARSORS[0]))
                elif "arrow" in vtype or "vector" in vtype:
                    draw_coloured_tri_vects(self.plt, self.ax, self.fig,
                                            what['deco'],
                                            (MESHX, MESHY, VARSORS, False,
                                             IKLE3))
                elif "angle" in vtype:
                    draw_coloured_tri_vects(self.plt, self.ax, self.fig,
                                            what['deco'],
                                            (MESHX, MESHY, VARSORS, True,
                                             IKLE3))
                else:
                    print('... do not know how to draw this SELAFIN type: ' + vtype)
                x0 = np.ravel(MESHX[IKLE3])
                y0 = np.ravel(MESHY[IKLE3])
                if self.dpar["roi"][0] == []:
                    self.dpar["roi"][0] = [np.min(x0), np.min(y0),
                                           np.max(x0), np.max(y0)]
                else:
                    self.dpar["roi"][0] = [min(self.dpar["roi"][0][0], np.min(x0)),
                                           min(self.dpar["roi"][0][1], np.min(y0)),
                                           max(self.dpar["roi"][0][2], np.max(x0)),
                                           max(self.dpar["roi"][0][3], np.max(y0))]

#TODO: Make it work
#            # /!\ WACLEO: Temporary fix because TOMAWAC's IOs names are not yet standard TELEMAC
#    if 'WACLEO' in typl.upper() or \
#        'SELAFIN' in typl.upper() or \
#        'slf' in typl.lower():
#
#        if what['type'].split(':')[1] == 'v-section':
#
#            # ~~> Loop on variables
#            for vtype in what['vars'].split(';'):
#                vtype = vtype.split(':')[1]
#
#                # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                if "mesh" in vtype or "wire" in vtype or "grid" in vtype:
#                    cast = self.get(typl,what)
#                    elements = cast.support
#                    # ~~> Draw/Dump (works with triangles and quads)
#                    draw_mesh_2d_elements(self.plt,what['deco'],elements)
#                    x0 = np.ravel(elements.T[0]); y0 = np.ravel(elements.T[1])
#                    if self.dpar["roi"][0] == []: self.dpar["roi"][0] = [ np.min(x0),np.min(y0),np.max(x0),np.max(y0) ]
#                    else: self.dpar["roi"][0] = [ min(self.dpar["roi"][0][0],np.min(x0)),min(self.dpar["roi"][0][1],np.min(y0)),max(self.dpar["roi"][0][2],np.max(x0)),max(self.dpar["roi"][0][3],np.max(y0)) ]
#                # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                else:
#                    cast = self.get(typl,what)
#                    MESHX,MESHZ,IKLE3 = cast.support
#                    VARSORS = cast.values
#                    # ~~> Multi-variables calculations
#                    if len(VARSORS) > 1:
#                        if "map" in vtype: VARSORS = [ np.sqrt(np.sum(np.power(np.dstack(VARSORS[0:3:2])[0],2),axis=1)) ]
#                    # ~~> Draw/Dump (multiple options possible)
#                    if "map" in vtype: draw_coloured_tri_maps(self.plt,what['deco'],(MESHX,MESHZ,IKLE3,VARSORS[0]))
#                    if "label" in vtype: drawLabeledTriContours(self.plt,what['deco'],(MESHX,MESHZ,IKLE3,VARSORS[0]))
#                    if "arrow" in vtype or "vector" in vtype: drawColouredTriVects(self.plt,what['deco'],(MESHX,MESHZ,VARSORS,False))
#                    if "angle" in vtype: drawColouredTriVects(self.plt,what['deco'],(MESHX,MESHZ,VARSORS,True))
#                    x0 = np.ravel(MESHX[IKLE3]); y0 = np.ravel(MESHZ[IKLE3])
#                    if self.dpar["roi"][0] == []: self.dpar["roi"][0] = [ np.min(x0),np.min(y0),np.max(x0),np.max(y0) ]
#                    else: self.dpar["roi"][0] = [ min(self.dpar["roi"][0][0],np.min(x0)),min(self.dpar["roi"][0][1],np.min(y0)),max(self.dpar["roi"][0][2],np.max(x0)),max(self.dpar["roi"][0][3],np.max(y0)) ]
#
#        elif what['type'].split(':')[1] == 'p-section':
#
#            # ~~> Loop on variables
#            for vtype in what['vars'].split(';'):
#                vtype = vtype.split(':')[1]
#
#                # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                # ~~> Draw triangles and quads
#                if "mesh" in vtype or "wire" in vtype or "grid" in vtype:
#                    cast = self.get(typl,what)
#                    elements = cast.support
#                    # ~~> Draw/Dump (works with triangles and quads)
#                    draw_mesh_2d_elements(self.plt,what['deco'],elements)
#                    x0 = np.ravel(elements.T[0]); y0 = np.ravel(elements.T[1])
#                    if self.dpar["roi"][0] == []: self.dpar["roi"][0] = [ np.min(x0),np.min(y0),np.max(x0),np.max(y0) ]
#                    else: self.dpar["roi"][0] = [ min(self.dpar["roi"][0][0],np.min(x0)),min(self.dpar["roi"][0][1],np.min(y0)),max(self.dpar["roi"][0][2],np.max(x0)),max(self.dpar["roi"][0][3],np.max(y0)) ]
#
#                # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#                # ~~> Extract variable data for only one time frame and one plane
#                else:
#                    cast = self.get(typl,what)
#                    MESHX,MESHY,IKLE3 = cast.support
#                    VARSORS = cast.values
#                    # ~~> Multi-variables calculations
#                    if len(VARSORS) > 1:
#                        if "map" in vtype: VARSORS = [ np.sqrt(np.sum(np.power(np.dstack(VARSORS[0:2])[0],2),axis=1)) ]
#                    # ~~> Draw/Dump (multiple options possible)
#                    if "map" in vtype: draw_coloured_tri_maps(self.plt,what['deco'],(MESHX,MESHY,IKLE3,VARSORS[0]))
#                    elif "label" in vtype: drawLabeledTriContours(self.plt,what['deco'],(MESHX,MESHY,IKLE3,VARSORS[0]))
#                    elif "arrow" in vtype or "vector" in vtype: drawColouredTriVects(self.plt,what['deco'],(MESHX,MESHY,VARSORS,False))
#                    elif "angle" in vtype: drawColouredTriVects(self.plt,what['deco'],(MESHX,MESHY,VARSORS,True))
#                    else: print( '... do not know how to draw this SELAFIN type: ' + vtype )
#                    x0 = np.ravel(MESHX[IKLE3]); y0 = np.ravel(MESHY[IKLE3])
#                    if self.dpar["roi"][0] == []: self.dpar["roi"][0] = [ np.min(x0),np.min(y0),np.max(x0),np.max(y0) ]
#                    else: self.dpar["roi"][0] = [ min(self.dpar["roi"][0][0],np.min(x0)),min(self.dpar["roi"][0][1],np.min(y0)),max(self.dpar["roi"][0][2],np.max(x0)),max(self.dpar["roi"][0][3],np.max(y0)) ]
#

        # ~~> unkonwn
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
        @brief Show the figure
        """
        deco(self.plt, self.upar, self.dpar)
        self.plt.show()
        self.plt.close()

    def save(self, file_name):
        """
        @brief Save the figure into a file
        @param file_name: file to save the figure into
        """
        deco(self.plt, self.upar, self.dpar)
        try:
            stat(path.split(file_name)[0])
        except:
            mkdir(path.split(file_name)[0])
        # if 'cb_separate' in self.upar and self.upar['cb_separate']:
        #     self.cbar.remove()
        #     self.plt.savefig(fileName)

        # Before saving the image, check if the user want to apply a ratio for
        # the axes.
        for ax in self.ax:
            if self.x_ratio is not None:
                locs = ax.get_xticks()
                label = [u'{}'.format(l / self.x_ratio) for l in locs]
                ax.set_xticklabels(label)
            if self.y_ratio is not None:
                locs = ax.get_yticks()
                label = [u'{}'.format(l / self.y_ratio) for l in locs]
                ax.set_yticklabels(label)

        self.plt.savefig(file_name, bbox_inches='tight')
        self.plt.close()

    # _____               ______________________________________________
    # ____/ Mesh Toolbox /_____________________________________________/
    #
    # drawMesh* applies to mesh of triangles / quads
    #   - by default this is drawn as a uni-colour wireframe
    #   - see also drawCoulouredMesh*
    # Note: triplot could be used but would not be valid for quads

    def draw_coloured_mesh_lines(self, edges, deco_user):
        """
        @brief do Nothing
        @param edges: unused
        @param deco_user: unused
        """
        pass
