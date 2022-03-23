
"""
Validation script for sedimentation in waqtel 3D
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

        # Simple sorption cas file

        cas = TelemacCas('t3d_waq3d_micropol_sorp.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        sed_cas = TelemacCas('waq_micropol_steer_sorp.cas', get_dico('waqtel'))
        sed_cas.set('SEDIMENT SETTLING VELOCITY', 0.)
        sed_cas.write('waq_micropol_tmp.cas')
        cas.set('WAQTEL STEERING FILE', 'waq_micropol_tmp.cas')
        self.add_study('vnv_sorp_par',
                       'telemac3d',
                       't3d_waq3d_micropol_sorp_par.cas',
                       cas=cas)
        del cas

        
        cas = TelemacCas('t3d_waq3d_micropol_sorp.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 1., 0., 0.])
        self.add_study('vnv_sed_sorp_par',
                       'telemac3d',
                       't3d_waq3d_micropol_sed_sorp_par.cas',
                       cas=cas)
        del cas

        cas = TelemacCas('t3d_waq3d_micropol_sorp.cas', get_dico('telemac3d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 0., 0.])
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_sed_par',
                       'telemac3d',
                       't3d_waq3d_micropol_sed_par.cas',
                       cas=cas)
        del cas

        cas = TelemacCas('t3d_waq3d_micropol_sorp.cas', get_dico('telemac3d'))
        cas.set('INITIAL VALUES OF TRACERS', [1., 0., 0., 1., 0.])
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_sed_desorp_par',
                       'telemac3d',
                       't3d_waq3d_micropol_sed_desorp_par.cas',
                       cas=cas)
        del cas 
    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        # self.check_epsilons('vnv_sorp:T3DRES',
        #                     'f3d_waq3d_micropol_sed.slf',
        #                     eps=[1.E-15])

        # # Comparison with the last time frame of the reference file.
        # self.check_epsilons('vnv_sorp_par:T3DRES',
        #                     'f3d_waq3d_micropol_sed.slf',
        #                     eps=[1.E-15])

        # Comparison between sequential and parallel run.
        # self.check_epsilons('vnv_sorp:T3DRES',
        #                     'vnv_sorp_par:T3DRES',
        #                     eps=[1.E-15])

    def _post(self):
        """
        Post-treatment processes
        """
        
        if not os.path.exists('img/sorp'):
            os.mkdir('img/sorp')

        for res_name, name in [('vnv_sorp_par:T3DRES', 'sorp'),
                               ('vnv_sed_par:T3DRES', 'sed'),
                               ('vnv_sed_sorp_par:T3DRES', 'sed_sorp'),
                               ('vnv_sed_desorp_par:T3DRES', 'sed_desorp')]:

            res = TelemacFile(self.get_study_file(res_name))

            # Getting array of time values from file
            times = res.times

            # List of points we want to display
            points = [[25., 0., 0]]

            data1 = res.get_timeseries_on_points('SUSPENDED LOAD', points)
            data2 = res.get_timeseries_on_points('BED SEDIMENTS', points)
            data3 = res.get_timeseries_on_points('MICRO POLLUTANT', points)
            data4 = res.get_timeseries_on_points('ABS. SUSP. LOAD.', points)
            data5 = res.get_timeseries_on_points('ABSORB. BED SED.', points)

            fig, ax = plt.subplots(figsize=(10, 5))

            #for each plot adding a history plot with a label node_(law)
            plot1d(ax, times, data1[0, :],
                   x_label='$t$ (s)',
                   y_label='tracer concentration',
                   plot_label='SPM ($SS$)(z=0m)')

            plot1d(ax, times, data2[0, :],
                   linewidth=2,
                   x_label='$t$ (s)',
                   y_label='tracer concentration',
                   plot_label='Bed sediment ($SF$)(z=0m)')

            plot1d(ax, times, data3[0, :],
                   x_label='$t$ (s)',
                   y_label='tracer concentration',
                   plot_label='C (z=0m)')

            plot1d(ax, times, data4[0, :],
                   linewidth=2,
                   x_label='$t$ (s)',
                   y_label='tracer concentration',
                   plot_label='$C_{ss}$ (z=0m)')

            plot1d(ax, times, data5[0, :],
                   linewidth=2,
                   x_label='$t$ (s)',
                   y_label='tracer concentration',
                   plot_label='$C_{f}$ (z=0m)')
            plt.grid(linestyle='--')
            ax.legend()
            fig_name = 'img/sorp/res_{}'.format(name)
            print(" "*8+'~> Plotting '+fig_name)
            plt.savefig(fig_name)
            plt.close('all')
            res.close()
