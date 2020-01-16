
"""
Validation script for flume_frazil
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from data_manip.computation.datetimes import compute_datetimes

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d', 'waqtel', 'khione']

    def _pre(self):
        """
        Defining the studies
        """
        # thermal model with fazil ice growth (serial)
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_frazil.cas')

        # thermal model with fazil ice growth (parallel)
        cas = TelemacCas('t2d_frazil.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_frazil_par.cas',
                       cas=cas)
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_1:T2DRES',
#                            'f2d_longflume.slf',
#                            eps=[1.E-3])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_2:T2DRES',
#                            'f2d_longflume.slf',
#                            eps=[1.E-3])
#
#        # Comparison between serial and parallel run.
#        self.check_epsilons('vnv_1:T2DRES',
#                            'vnv_2:T2DRES',
#                            eps=[1.])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_actions import plot2d_scalar_filled_contour
        from postel.plot_vnv import vnv_plot2d,\
            vnv_plot1d_polylines, vnv_plot1d_history
        import datetime
        import matplotlib.pyplot as plt

        geo, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)
        res_vnv_1 = TelemacFile(self.get_study_file('vnv_1:T2DRES'))
        res_vnv_2 = TelemacFile(self.get_study_file('vnv_2:T2DRES'))

        #======================================================================
        # DESCRIPTION PLOTS:
        #
        #Plotting mesh
        vnv_plot2d(\
            'BOTTOM',
            geo,
            record=0,
            plot_mesh=True,
            annotate_bnd=True,
            filled_contours=False,
            fig_size=(14, 2.5),
            fig_name='img/mesh',
            x_label='$x$ $(m)$',
            y_label='$y$ $(m)$',)

        # Plotting bottom
        vnv_plot2d(\
            'BOTTOM',
            geo,
            record=0,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/bottom',
            x_label='$x$ $(m)$',
            y_label='$y$ $(m)$',
            cbar_label='Bottom (m)')

        #----------------------------------------------------------------------
        res = res_vnv_1

        # Plotting profiles
        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res,
            legend_labels='free surface',
            record=-1,
            poly=[[0., 75.], [10000., 75.]],
            poly_number=[50],
            fig_size=(10, 3),
            y_label='$z$ $(m)$',
            x_label='$x$ $(m)$',
            fig_name='img/profile_elevation',
            plot_bottom=True)

        tf = res_vnv_2.times[-1]
        times = [tf/10., 2.*tf/10., 3.*tf/10., 4.*tf/10.,  5.*tf/10., tf]

        vnv_plot1d_polylines(\
            'TEMPERATURE',
            res,
            legend_labels='',
            time=times,
            poly=[[0., 75.], [10000., 75.]],
            poly_number=[150],
            fig_size=(10, 4),
            y_label='$T$ $(\degree C)$',
            x_label='$x$ $(m)$',
            fig_name='img/profile_T',
            plot_bottom=False)

        ck = [1,2,3,4]
        for i in ck:
          vnv_plot1d_polylines(\
              'FRAZIL {}'.format(i),
              res,
              legend_labels='',
              time=times,
              poly=[[0., 75.], [10000., 75.]],
              poly_number=[150],
              fig_size=(10, 4),
              y_label='$C_{}$ (volume fraction)'.format(i),
              x_label='$x$ $(m)$',
              fig_name='img/profile_C{}'.format(i),
              plot_bottom=False)

          vnv_plot1d_history(\
              'FRAZIL {}'.format(i),
              res,
              '',
              fig_size=(10, 4),
              points=[[8000., 75.]],
              points_labels=['(x=8000, y=75)'],
              fig_name='img/history_C{}'.format(i))

        # Closing files
        geo.close()
        res_vnv_1.close()
        res_vnv_2.close()

