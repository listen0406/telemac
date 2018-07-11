r"""@author TELEMAC-MASCARET Consortium

     @brief
"""
from postel.mtlplots.param_axe import set_param_unique
from postel.mtlplots.param_axe import get_param_unique
from postel.mtlplots.param_axe import put_in_list

class Axes(object):
    """
    Class where we store all the parameter corresponding to an Axe
    """
    def __init__(self, deco_user):

        self.paramFont = {'fontsize_x': {'name': 'fontsize', 'val': None},
                          'fontsize_y': {'name': 'fontsize', 'val': None},
                          'fontsize_z': {'name': 'fontsize', 'val': None},
                          'label_x': {'name': 'set_xlabel', 'val': None},
                          'label_y': {'name': 'set_ylabel', 'val': None},
                          'label_z': {'name': 'set_zlabel', 'val': None},
                          'font_x': {'name': 'font', 'val': None},
                          'font_y': {'name': 'font', 'val': None},
                          'font_z': {'name': 'font', 'val': None},
                         }
        self.paramTick = {\
                          'fontsize_xticks': {'name': 'set_fontsize', 'val': None},
                          'fontsize_yticks': {'name': 'set_fontsize', 'val': None},
                          'fontsize_zticks': {'name': 'set_fontsize', 'val': None},
                         }
        self.paramType = {'aspect': {'name': 'set_aspect', 'val': None},
                          'adjustable': {'name': 'adjustable', 'val': None},
                         }
        self.paramLim = {'lim_x': {'name': 'set_xlim', 'val': None},
                         'lim_y': {'name': 'set_ylim', 'val': None},
                         'lim_z': {'name': 'set_zlim', 'val': None},
                         'axe.nmarge': {'name': 'north_marge', 'val': 0.02},
                         'axe.smarge': {'name': 'south_marge', 'val': 0.02},
                         'axe.emarge': {'name': 'est_marge', 'val': 0.02},
                         'axe.wmarge': {'name': 'west_marge', 'val': 0.02},
                        }

        self.paramLegend = {'legend': {'name': 'legend', 'val': None},
                            'legend.labels': {'name': 'label', 'val': None},
                            'legend.position': {'name': 'loc', 'val': None},
                            'legend.borderaxespad': {'name': 'borderaxespad',
                                                     'val': None},
                            'legend.ncol': {'name': 'ncol', 'val': None},
                           }

        self.paramAnnote = {'annotation': {'name': 'annotate', 'val': None},
                            'annotation.xy': {'name': 'xy', 'val': None},
                            'annotation.xycoords': {'name': 'xycoords',
                                                    'val': 'data'},
                            'annotation.textcoords': {'name': 'textcoords',
                                                      'val': None},
                            'annotation.xytext': {'name': 'xytext', 'val': None},
                            'annotation.arrowprops': {'name': 'arrowprops',
                                                      'val': dict(facecolor='black', width=1.)},
                            'point.annotate': {'name': 'plot', 'val': None},
                            'point.annotate.marker': {'name': 'marker', 'val': 'o'},
                           }
        self.get_param(deco_user)

    def get_param(self, deco_user):
        """
        Get all the parameter for the Axe
        @param deco_user:
        @return:
        """
        get_param_unique(deco_user, self.paramFont)
        get_param_unique(deco_user, self.paramTick)
        get_param_unique(deco_user, self.paramType)
        get_param_unique(deco_user, self.paramLim)
        get_param_unique(deco_user, self.paramLegend)
        get_param_unique(deco_user, self.paramAnnote)
        if self.paramAnnote['point.annotate']['val'] is not None and \
            self.paramAnnote['point.annotate']['val']:

            self.paramAnnote['point.annotate']['val'] = \
                    self.paramAnnote['annotation.xy']['val']
            if isinstance(self.paramAnnote['point.annotate']['val'], list):
                self.paramAnnote['point.annotate.y'] = {}
                self.paramAnnote['point.annotate.y']['name'] = 'y'
                self.paramAnnote['point.annotate.y']['val'] = []
                for idx, (x, y) in \
                          enumerate(self.paramAnnote['point.annotate']['val']):
                    #TODO: be careful before it was point.annotate in the next line
                    self.paramAnnote['point.annotate.y']['val'][idx] = x
                    self.paramAnnote['point.annotate.y']['val'].append(y)
        if isinstance(self.paramAnnote['annotation.xy']['val'], list):
            nb_val = len(self.paramAnnote['annotation.xy']['val'])

            res = put_in_list(self.paramAnnote['annotation.arrowprops'], nb_val)
            self.paramAnnote['annotation.arrowprops']['val'] = res

            res = put_in_list(self.paramAnnote['annotation.xycoords'], nb_val)
            self.paramAnnote['annotation.xycoords']['val'] = res

            res = put_in_list(self.paramAnnote['annotation.textcoords'], nb_val)
            self.paramAnnote['annotation.textcoords']['val'] = res

            res = put_in_list(self.paramAnnote['point.annotate.marker'], nb_val)
            self.paramAnnote['point.annotate.marker']['val'] = res

    def set_param(self, ax, pfont=True, paspect=True, plegend=True, plim=True,
                      pticks=True, pannotate=True):
        """
        Apply all the parameter. But we can choose to not update a specific
        parameter with the boolean parameter
        @param ax:
        @param pfont:
        @param paspect:
        @param plegend:
        @param plim:
        @param pticks:
        @return:
        """
        legend = None
        if pfont:
            set_param_unique(ax, self.paramFont, 'label_x', '_x')
            set_param_unique(ax, self.paramFont, 'label_y', '_y')
            set_param_unique(ax, self.paramFont, 'label_z', '_z')

        if paspect:
            set_param_unique(ax, self.paramType, 'aspect', 'adjustable')

        if plegend:
            legend = set_param_unique(ax, self.paramLegend, 'legend', 'legend.')

        if plim:
            set_param_unique(ax, self.paramLim, 'lim_x', 'dumb')
            set_param_unique(ax, self.paramLim, 'lim_y', 'dumb')
            set_param_unique(ax, self.paramLim, 'lim_z', 'dumb')

        if pticks:
            for tick in ax.xaxis.get_major_ticks():
                set_param_unique(tick.label, self.paramTick, 'fontsize_xticks',
                                 'dumb')
            for tick in ax.yaxis.get_major_ticks():
                set_param_unique(tick.label, self.paramTick, 'fontsize_yticks',
                                 'dumb')
            try:
                for tick in ax.zaxis.get_major_ticks():
                    set_param_unique(tick.label, self.paramTick, 'fontsize_zticks',
                                     'dumb')
            except:
                None

        if pannotate:
            if isinstance(self.paramAnnote['annotation.xy']['val'], list):
                for i, elem in enumerate(self.paramAnnote['annotation.xy']['val']):
                    set_param_unique(ax, self.paramAnnote, 'annotation',
                                     'annotation.', index=i)
                    if self.paramAnnote['point.annotate']['val'] is not None:
                        set_param_unique(ax, self.paramAnnote, 'point.annotate',
                                         'point.annotate.', index=i)
            else:
                set_param_unique(ax, self.paramAnnote, 'annotation', 'annotation.')
                if self.paramAnnote['point.annotate']['val'] is not None:
                    set_param_unique(ax, self.paramAnnote, 'point.annotate',
                                     'point.annotate.')


        return {'legend': legend}
