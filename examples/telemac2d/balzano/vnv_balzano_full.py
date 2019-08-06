
"""
Validation script for balzano
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of balzano
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 3
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        #======================================================================
        # charac run
        self.add_study('char_seq', 'telemac2d', 't2d_balzano-charac.cas')
        # charac run in parallel
        cas = TelemacCas('t2d_balzano-charac.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('char_par', 'telemac2d', 't2d_balzano-charac_par.cas', cas=cas)
        del cas

        #======================================================================
        # Nerd run
        self.add_study('nerd_seq', 'telemac2d', 't2d_balzano-nerd.cas')
        # Nerd run in parallel
        cas = TelemacCas('t2d_balzano-nerd.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('nerd_par', 'telemac2d', 't2d_balzano-nerd_par.cas', cas=cas)
        del cas

        #======================================================================
        # eria run
        self.add_study('eria_seq', 'telemac2d', 't2d_balzano-eria.cas')
        # eria run in parallel
        cas = TelemacCas('t2d_balzano-eria.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('eria_par', 'telemac2d', 't2d_balzano-eria_par.cas', cas=cas)
        del cas

        #======================================================================
        # kin1 run
        self.add_study('kin1_seq', 'telemac2d', 't2d_balzano-cin1.cas')
        # kin1 run in parallel
        cas = TelemacCas('t2d_balzano-cin1.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('kin1_par', 'telemac2d', 't2d_balzano-cin1_par.cas', cas=cas)
        del cas

        #======================================================================
        # hllc run
        self.add_study('hllc_seq','telemac2d','t2d_balzano-hllc.cas')
        # hllc run in parallel
        cas = TelemacCas('t2d_balzano-hllc.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('hllc_par', 'telemac2d', 't2d_balzano-hllc_par.cas', cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """
        self.check_epsilons('eria_seq:T2DRES',
                            'f2d_balzano.slf',
                            eps=[2., 2., 1.1, 0.1, 1.e-8, 3., 4., 2., 1.e-8])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plotbar_cpu_times,  \
                 vnv_plot1d_polylines, vnv_plot1d_history, vnv_plot1d
        import numpy as np
        from os import path
        #======================================================================
        # DESCRIPTION PLOTS:
        #
        # Plot 2d mesh and boundaries:
        geo_file = self.get_study_file('nerd_seq:T2DGEO')
        bnd_file = self.get_study_file('nerd_seq:T2DCLI')
        geo_res = TelemacFile(geo_file, bnd_file=bnd_file)

        vnv_plot2d('BOTTOM', geo_res,
            record=0,
            fig_size=(12, 2),
            fig_name="img/t2d_balzano_mesh",
            annotate_bnd=True,
            plot_mesh=True)

        # get NERD sequential result
        nerd_res_file = self.get_study_file('nerd_seq:T2DRES')
        nerd_res = TelemacFile(nerd_res_file)

        # Plot initial condition in slice plane:
        vnv_plot1d_polylines('FREE SURFACE', nerd_res, 'initial elevation',
            fig_size=(6, 5),
            record=0,
            fig_name='img/bathymetry1D',
            plot_bottom=True)

        #======================================================================
        # COMPARISON OF NUMERICAL SCHEMES:
        #
        #----------------------------------------------------------------------
        # Computation time:
        vnv_plotbar_cpu_times(self.action_time,
             fig_size=(6, 4),
             fig_name='img/t2d_balzano_cpu_times')

        #----------------------------------------------------------------------
        # get a list of all sequential results:
        res_list = []
        res_labels = []
        for name, study in self.studies.items():
            # Keep only sequential results:
            if 'seq' in name:
                file =  self.get_study_file(name + ':T2DRES')
                res_list.append(TelemacFile(file))
                res_labels.append(name.split('_')[0].upper())

        #----------------------------------------------------------------------
        # Accuracy of free surface and velocity (1D slice):
        records = [i for i in range(10)]
        for idx, record in enumerate(records):
            vnv_plot1d_polylines('FREE SURFACE', res_list,
                legend_labels=res_labels,
                record=record,
                fig_size=(6, 5),
                ref_file="DATA/analytical.txt",
                ref_label='analytic $t_\\infty$',
                y_label='z (m)',
                x_label='x (m)',
                fig_name='img/SL_{}'.format(int(res_list[0].times[record])),
                plot_bottom=True)

        records = [res_list[0].ntimestep - 1 - records[i] for i in range(10)]
        for idx, record in enumerate(records):
            vnv_plot1d_polylines('FREE SURFACE', res_list,
                legend_labels=res_labels,
                record=record,
                fig_size=(6, 5),
                ref_file="DATA/analytical.txt",
                ref_label='analytic $t_\\infty$',
                y_label='z (m)',
                x_label='x (m)',
                fig_name='img/SL_{}'.format(int(res_list[0].times[record])),
                plot_bottom=True)

            vnv_plot1d_polylines('VELOCITY U', res_list,
                legend_labels=res_labels,
                record=record,
                fig_size=(6, 5),
                y_label='z (m)',
                x_label='x (m)',
                fig_name='img/U_{}'.format(int(res_list[0].times[record])),
                plot_bottom=True)

        #----------------------------------------------------------------------
        # Accuracy of free surface and velocity at outlet boundary:
        vnv_plot1d_history('FREE SURFACE', res_list,
            legend_labels=res_labels, fig_size=(10, 4),
            points=[[8000., 600.]],
            points_labels=['(x=8000, y=600)'],
            ref_file="DATA/SL_downstream.txt",
            ref_label='analytic $t_\\infty$',
            fig_name="img/SL_downstream",
            x_label='z (m)', y_label='time (s)')

        vnv_plot1d_history('FREE SURFACE', res_list,
            legend_labels=res_labels, fig_size=(10, 4),
            points=[[10000., 600.]],
            points_labels=['(x=10000, y=600)'],
            ref_file="DATA/SL_downstream.txt",
            ref_label='analytic $t_\\infty$',
            fig_name="img/SL_downstream_2",
            x_label='z (m)', y_label='time (s)')

        for idx, lab in enumerate(res_labels):
            vnv_plot1d_history('FREE SURFACE', res_list[idx],
                legend_labels=lab, fig_size=(10, 4),
                points=[[8000., 600.]],
                points_labels=['(x=8000, y=600)'],
                ref_file="DATA/SL_downstream.txt",
                ref_label='analytic $t_\\infty$',
                fig_name="img/SL_downstream_{}".format(lab),
                x_label='z (m)', y_label='time (s)')

        vnv_plot1d_history('VELOCITY U', res_list,
            legend_labels=res_labels, fig_size=(10, 4),
            points=[[8000., 600.]],
            points_labels=['(x=8000, y=600)'],
            fig_name="img/U_downstream",
            x_label='z (m)', y_label='time (s)')

        #----------------------------------------------------------------------
        # Accuracy of free surface and velocity at the reservoir:
        vnv_plot1d_history('FREE SURFACE', res_list,
            legend_labels=res_labels, fig_size=(10, 4),
            points=[[3600., 600.]],
            points_labels=['(x=3600, y=600)'],
            ref_file="DATA/SL_reservoir.txt",
            ref_label='analytic $t_\\infty$',
            fig_name="img/SL_reservoir",
            x_label='z (m)', y_label='time (s)')

        vnv_plot1d_history('VELOCITY U', res_list,
            legend_labels=res_labels, fig_size=(10, 4),
            points=[[3600., 600.]],
            points_labels=['(x=3600, y=600)'],
            fig_name="img/U_reservoir",
            x_label='z (m)', y_label='time (s)')

        #----------------------------------------------------------------------
        # Errors:
        #TODO:
        # - Seq vs Par error at final time (barplot)
        # - Errors timeseries
        # - Convergence plot

        #----------------------------------------------------------------------
        # Energy balance:
        times_list = []
        ec_list = [] # kinetic energy
        ep_list = [] # potential energy
        em_list = [] # total energy

        for name, study in self.studies.items():
            if 'seq' in name:
                nerd_seq_energy_file = path.join(
                    self.get_vnv_working_dir(name),'energy_balance.txt')
                energy = np.genfromtxt(nerd_seq_energy_file)
                times_list.append(energy[:, 0])
                ec_list.append(energy[:, 1])
                ep_list.append(energy[:, 2])
                em_list.append(energy[:, 3])

        vnv_plot1d(times_list, ec_list, res_labels,
           x_label='time (s)',
           y_label='$E_c$',
           fig_name='img/KineticETime')

        vnv_plot1d(times_list, ep_list, res_labels,
           x_label='time (s)',
           y_label='$E_p$',
           fig_name='img/PotentialETime')

        vnv_plot1d(times_list, em_list, res_labels,
           x_label='time (s)',
           y_label='$E_m$',
           fig_name='img/MechanicalETime')

        #----------------------------------------------------------------------
        # Mass balance:
        times_list = []
        mass_loss_list = []

        for name, study in self.studies.items():
            if 'seq' in name:
                nerd_seq_energy_file = path.join(
                    self.get_vnv_working_dir(name),'mass_balance.txt')
                energy = np.genfromtxt(nerd_seq_energy_file)
                times_list.append(energy[:, 0])
                mass_loss_list.append(energy[:, 2])

        vnv_plot1d(times_list, mass_loss_list, res_labels,
           x_label='time (s)',
           y_label='$M-M_0$',
           fig_name='img/Mass_balance')

