
"""
Validation script for erosion in waqtel 3D
"""
import os
import matplotlib.pyplot as plt
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot_vnv import vnv_plot2d
from postel.plot1d import plot1d

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac3d', 'waqtel']

    def _pre(self):
        """
        Defining the studies
        """

        # Domain initialisation with constant speed

        cas = TelemacCas('t3d_waq3d_micropol_init.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_init',
                       'telemac3d',
                       't3d_waq3d_micropol_init.cas',
                       cas=cas)

        # Erosion of bump of sediment

        cas = TelemacCas('t3d_waq3d_micropol_bump.cas', get_dico('telemac3d'))
        self.add_study('vnv_bump',
                       'telemac3d',
                       't3d_waq3d_micropol_bump.cas',
                       cas=cas)

        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_bump_par',
                       'telemac3d',
                       't3d_waq3d_micropol_bump_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_bump:T3DRES',
                            'f3d_waq3d_micropol_bump.slf',
                            eps=[1.E-5])
                            #eps=[1.E-6, 1.E-6, 1.E-6, 1.E-6,
                            #     1.E-15, 1.E-15, 1.E-15, 1.E-15, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_init:T3DRES',
                            'f3d_waq3d_micropol_init.slf',
                            eps=[1.E-6, 1.E-6, 1.E-6, 1.E-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_bump_par:T3DRES',
                            'f3d_waq3d_micropol_bump.slf',
                            eps=[1.E-5])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_bump:T3DRES',
                            'vnv_bump_par:T3DRES',
                            eps=[1.E-5])

    def _post(self):
        """
        Post-treatment processes
        """
        if not os.path.exists('img/bump'):
            os.mkdir('img/bump')

        t3dres = self.get_study_file('vnv_bump:T3DRES')
        res = TelemacFile(t3dres)

        #Plotting mesh
        vnv_plot2d('ELEVATION Z',
                   res,
                   plot_mesh=True,
                   fig_size=(20, 5),
                   fig_name='img/bump/res_mesh')

        vnv_plot2d('ELEVATION Z',
                   res,
                   poly=[[0., 0.0], [10., 0.]],
                   record=-1,
                   plot_mesh=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   fig_size=(20, 5),
                   fig_name='img/bump/res_mesh_section')

        # Plotting VELOCITY U at -1

        vnv_plot2d('VELOCITY U',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='m/s',
                   fig_size=(20, 5),
                   fig_name='img/bump/velocity_cut_f')

        vnv_plot2d('BED SEDIMENTS',
                   res,
                   record=0,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='kg/m$^2$',
                   fig_name="img/bump/SF_i",
                   filled_contours=True)

        vnv_plot2d('BED SEDIMENTS',
                   res,
                   record=-1,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='kg/m$^2$',
                   fig_name="img/bump/SF_f",
                   filled_contours=True)

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='g/l',
                   fig_size=(20, 5),
                   fig_name='img/bump/SS_f')

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=5,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='g/l',
                   fig_size=(20, 5),
                   fig_name='img/bump/SS_mid1')

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=75,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='g/l',
                   fig_size=(20, 5),
                   fig_name='img/bump/SS_mid2')


        # Comparison of tracers (1D slice):

        # Getting array of time values from file
        times = res.times

        # List of points we want to display
        points = [[6., 0., 0]]

        data1 = res.get_timeseries_on_points('SUSPENDED LOAD', points)
        data2 = res.get_timeseries_on_points('BED SEDIMENTS', points)
        fig, ax = plt.subplots(figsize=(10, 5))

        # for each plot adding a history plot with a label node_(law)

        plot1d(ax, times, data1[0, :],
               color='olive',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='SPM ($SS$)(z=0m)')

        plot1d(ax, times, data2[0, :],
               linewidth=2,
               color='red',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='Bed sediment ($SF$)(z=0m)')

        ax.legend()
        fig_name = 'img/bump/res_bump'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        # Tracer animation

        # if not os.path.exists('img/bump/anim'):
        #     os.mkdir('img/bump/anim')
        # for k in range(150):
        #     vnv_plot2d('SUSPENDED LOAD',
        #                res,
        #                poly=[[0., 0.], [10, 0.]],
        #                record=k,
        #                filled_contours=True,
        #                vmin=-0.1,
        #                vmax=30,
        #                x_label='$x$ (m)', y_label='$z$ (m)',
        #                cbar_label='g/l',
        #                fig_size=(20, 5),
        #                fig_name='img/bump/anim/SS'+str(k))

        #     vnv_plot2d('BED SEDIMENTS',
        #                res,
        #                xlim=[0, 10],
        #                record=k,
        #                filled_contours=True,
        #                vmin=-0.1,
        #                vmax=20,
        #                x_label='$x$ (m)', y_label='$y$ (m)',
        #                cbar_label='kg/m$^2$',
        #                fig_size=(20, 5),
        #                fig_name='img/bump/anim/SF'+str(k))
