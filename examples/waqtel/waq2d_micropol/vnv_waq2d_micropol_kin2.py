
"""
Validation script for waq2d_micropol
"""
import math
import numpy as np
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d', 'waqtel']

    def _pre(self):
        """
        Defining the studies
        """

        # water quality- dissolved biomas process
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas')

        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2_par.cas',
                       cas=cas)

        del cas

        # sedimentation and desorption
        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        # sedimentation in a lake at rest
        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 0., 0.])
        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 0., 0.])
        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        #  sorption
        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        sed_cas = TelemacCas('waq_micropol_steer_kin2.cas', get_dico('waqtel'))
        sed_cas.set('SEDIMENT SETTLING VELOCITY', 0.)
        sed_cas.write('waq_micropol_tmp.cas')
        cas.set('WAQTEL STEERING FILE', 'waq_micropol_tmp.cas')
        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)
        del cas

        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        sed_cas = TelemacCas('waq_micropol_steer_kin2.cas', get_dico('waqtel'))
        sed_cas.set('SEDIMENT SETTLING VELOCITY', 0.)
        sed_cas.write('waq_micropol_tmp.cas')
        cas.set('WAQTEL STEERING FILE', 'waq_micropol_tmp.cas')
        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        # sedimentation and desorption with decay
        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 1., 0.])
        sed_cas = TelemacCas('waq_micropol_steer_kin2.cas', get_dico('waqtel'))
        sed_cas.set('EXPONENTIAL DESINTEGRATION CONSTANT', 1.13E-2)
        sed_cas.write('waq_micropol_tmp.cas')
        cas.set('WAQTEL STEERING FILE', 'waq_micropol_tmp.cas')
        self.add_study('vnv_9',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas

        cas = TelemacCas('t2d_waq2d_micropol_kin2.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 1., 0.])
        sed_cas = TelemacCas('waq_micropol_steer_kin2.cas', get_dico('waqtel'))
        sed_cas.set('EXPONENTIAL DESINTEGRATION CONSTANT', 1.13E-2)
        sed_cas.write('waq_micropol_tmp.cas')
        cas.set('WAQTEL STEERING FILE', 'waq_micropol_tmp.cas')
        self.add_study('vnv_10',
                       'telemac2d',
                       't2d_waq2d_micropol_kin2.cas',
                       cas=cas)

        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_waq2d_micropol_kin2.slf',
                            eps=[1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_waq2d_micropol_kin2.slf',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_7:T2DRES',
                            'vnv_8:T2DRES',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_9:T2DRES',
                            'vnv_10:T2DRES',
                            eps=[1.E-15])


    def _post(self):
        """
        Post-treatment processes
        """

        from postel.plot_vnv import vnv_plot2d
        import matplotlib.pyplot as plt
        from postel.plot1d import plot1d

        # Getting geometry file
        geo, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)

        # Plotting mesh
        vnv_plot2d('',
                   geo,
                   plot_mesh=True,
                   fig_size=(7., 7.),
                   fig_name='img/res_mesh')

        # Getting files
        for res_name, name in [('vnv_1:T2DRES', '1_0_0_1_0_kin2'),
                               ('vnv_3:T2DRES', '1_0_1_0_0_kin2'),
                               ('vnv_5:T2DRES', '1_0_0_0_0_kin2'),
                               ('vnv_7:T2DRES', '1_0_1_0_0_w_0_kin2'),
                               ('vnv_9:T2DRES', '1_0_0_1_0_decay_kin2')]:
            res = TelemacFile(self.get_study_file(res_name))

            #
#            Plotting final condition for Traceur 1 (at -1)
           # vnv_plot2d('Traceur 1',
           #            res,
           #            poly=[[10, 110], [210, 110]],
           #            record=-1,
           #            filled_contours=True,
           #            x_label='$x$ (m)', y_label='$z$ (m)',
           #            cbar_label='Tracer 1',
           #            fig_size=(20, 5),
           #            fig_name='img/res_ta1')

            #----------------------------------------------------------------------
            # Comparison of tracers (1D slice):

            # Getting array of time values from file
            times = res.times/86400.

            # List of points we want to display
            points = [[0., 0.]]

            # Getting tracer values over time for each point of extraction
            data1 = res.get_timeseries_on_points('SUSPENDED LOAD', points)
            data2 = res.get_timeseries_on_points('BED SEDIMENTS', points)
            data3 = res.get_timeseries_on_points('MICRO POLLUTANT', points)
            data4 = res.get_timeseries_on_points('ABS. SUSP. LOAD.', points)
            data5 = res.get_timeseries_on_points('ABSORB. BED SED.', points)
            data6 = res.get_timeseries_on_points('ABS. SUSP. LOAD2', points)
            data7 = res.get_timeseries_on_points('ABSORB. BED SED2', points)

            # Initialising figure
            fig, ax = plt.subplots(figsize=(10, 5))

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data1[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='SPM ($SS$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data2[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Bed sediment ($SF$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data5[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Adsorbed bed sediment ($C_{ff}$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data7[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Adsorbed bed sediment 2 ($C_{ff2}$)')

            # Displaying legend
            ax.legend()

            fig_name = 'img/res_tracers_S_{}'.format(name)
            print(" "*8+'~> Plotting '+fig_name)
            plt.savefig(fig_name)
            plt.close('all')

            # Initialising figure
            fig, ax = plt.subplots(figsize=(10, 5))

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data1[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='SPM ($SS$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data2[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Bed sediment ($SF$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data3[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Dissolved micropollutant ($C$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data4[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Adsorbed suspended load ($C_{SS}$)')

            # for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data6[0, :],
                   x_label='$t$ (days)',
                   y_label='tracer concentration',
                   plot_label='Adsorbed suspended load 2 ($C_{SS2}$)')

            # Displaying legend
            ax.legend()

            fig_name = 'img/res_tracers_V_{}'.format(name)
            print(" "*8+'~> Plotting '+fig_name)
            plt.savefig(fig_name)
            plt.close('all')
            res.close()
