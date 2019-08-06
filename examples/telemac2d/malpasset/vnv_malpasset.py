
"""
Validation script for Malpasset
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of Malpasset
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        # malpasset scalar mode
        self.add_study('nerd_seq',
                       'telemac2d',
                       't2d_malpasset-nerd.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-nerd.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('nerd_par',
                       'telemac2d',
                       't2d_malpasset-nerd_par.cas',
                       cas=cas)
        del cas

        # malpasset scalar mode
        self.add_study('eria_seq',
                       'telemac2d',
                       't2d_malpasset-eria.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-eria.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('eria_par',
                       'telemac2d',
                       't2d_malpasset-eria_par.cas',
                       cas=cas)
        del cas


        # malpasset scalar mode
        self.add_study('char_seq',
                       'telemac2d',
                       't2d_malpasset-char.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-char.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('char_par',
                       'telemac2d',
                       't2d_malpasset-char_par.cas',
                       cas=cas)
        del cas

        # malpasset scalar mode
        self.add_study('fine_seq',
                       'telemac2d',
                       't2d_malpasset-fine.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-fine.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('fine_par',
                       'telemac2d',
                       't2d_malpasset-fine_par.cas',
                       cas=cas)
        del cas

        # malpasset scalar mode
        self.add_study('prim_seq',
                       'telemac2d',
                       't2d_malpasset-prim.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-prim.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('prim_par',
                       'telemac2d',
                       't2d_malpasset-prim_par.cas',
                       cas=cas)
        del cas

        # malpasset scalar mode
        self.add_study('cin1_seq',
                       'telemac2d',
                       't2d_malpasset-cin1.cas')

        # malpasset parallel mode
        cas = TelemacCas('t2d_malpasset-cin1.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('cin1_par',
                       'telemac2d',
                       't2d_malpasset-cin1_par.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('nerd_seq:T2DRES',
                            'f2d_malpasset-nerd.slf',
                            eps=[16., 12., 13., 13., 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('nerd_par:T2DRES',
                            'f2d_malpasset-nerd.slf',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('nerd_seq:T2DRES',
                            'nerd_par:T2DRES',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('eria_seq:T2DRES',
                            'f2d_malpasset-eria.slf',
                            eps=[17., 14., 12., 12., 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('eria_par:T2DRES',
                            'f2d_malpasset-eria.slf',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('eria_seq:T2DRES',
                            'eria_par:T2DRES',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('char_seq:T2DRES',
                            'f2d_malpasset-char.slf',
                            eps=[13., 15., 8., 8., 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('char_par:T2DRES',
                            'f2d_malpasset-char.slf',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('char_seq:T2DRES',
                            'char_par:T2DRES',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('fine_seq:T2DRES',
                            'f2d_malpasset-fine.slf',
                            eps=[11., 11., 9., 9., 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('fine_par:T2DRES',
                            'f2d_malpasset-fine.slf',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('fine_seq:T2DRES',
                            'fine_par:T2DRES',
                            eps=[20, 20, 20, 20, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('prim_seq:T2DRES',
                            'f2d_malpasset-prim.slf',
                            eps=[1E-1, 1E-1, 1E-1, 1E-1, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('prim_par:T2DRES',
                            'f2d_malpasset-prim.slf',
                            eps=[1.E-1, 1.E-1, 1.E-1, 1.E-1, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('prim_seq:T2DRES',
                            'prim_par:T2DRES',
                            eps=[1.E-1, 1.E-1, 1.E-1, 1.E-1, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('cin1_seq:T2DRES',
                            'f2d_malpasset-cin1.slf',
                            eps=[72., 24., 1.E-1, 1.E-1, 1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('cin1_par:T2DRES',
                            'f2d_malpasset-cin1.slf',
                            eps=[200, 200, 20, 20, 1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('cin1_seq:T2DRES',
                            'cin1_par:T2DRES',
                            eps=[200, 200, 20, 20, 1.E-15])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines
        # Getting files
        vnv_1_t2dgeo = self.get_study_file('nerd_seq:T2DGEO')
        vnv_7_t2dgeo = self.get_study_file('fine_seq:T2DGEO')
        res_vnv_1_t2dgeo = TelemacFile(vnv_1_t2dgeo)
        res_vnv_7_t2dgeo = TelemacFile(vnv_7_t2dgeo)

        # get a list of all sequential results:
        res_list = []
        res_labels = []
        for name in self.studies:
            # Keep only sequential results:
            if 'seq' in name:
                file = self.get_study_file(name + ':T2DRES')
                res_list.append(TelemacFile(file))
                res_labels.append(name.split('_')[0].upper())

        xlim = [4500., 5500.]
        ylim = [3900., 4500.]

        #======================================================================
        # DESCRIPTION PLOTS:
        #
        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   fig_size=(14, 7),
                   fig_name='img/Mesh_small')
        vnv_plot2d('',
                   res_vnv_7_t2dgeo,
                   plot_mesh=True,
                   fig_size=(14, 7),
                   fig_name='img/Mesh_large')
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   fig_size=(14, 8),
                   xlim=xlim, ylim=ylim,
                   fig_name='img/Mesh_small_dam')
        vnv_plot2d('',
                   res_vnv_7_t2dgeo,
                   plot_mesh=True,
                   fig_size=(14, 8),
                   xlim=xlim, ylim=ylim,
                   fig_name='img/Mesh_large_dam')

        #----------------------------------------------------------------------
        # Plotting BOTTOM at 0
        vnv_plot2d('BOTTOM',
                   res_list[0],
                   record=0,
                   fig_size=(16, 7),
                   fig_name='img/bathymetry',
                   filled_contours=True)

        #======================================================================
        # COMPARISON OF NUMERICAL SCHEMES:
        #
        #----------------------------------------------------------------------
        # Plotting VELOCITY and WATER DEPTH maps:
        for idx, res in enumerate(res_list):
            fig_name = 'img/Velocity100_{}'.format(res_labels[idx].lower())
            vnv_plot2d('VELOCITY', res,
                       var_type='vector',
                       record=1,
                       fig_size=(14, 7),
                       xlim=xlim, ylim=ylim,
                       fig_name=fig_name,
                       filled_contours=True,
                       mask_tidal_flats=True,
                       tidal_flats_threshold=0.01,
                       plot_mesh=True,
                       plot_only_dry_mesh=True,
                       vectors=True,
                       vectors_normalize=True,
                       vectors_scale=30)

            fig_name = 'img/WDVelocity100_{}'.format(res_labels[idx].lower())
            vnv_plot2d('WATER DEPTH', res,
                       var_type='scalar',
                       record=1,
                       fig_size=(14, 7),
                       xlim=xlim, ylim=ylim,
                       fig_name=fig_name,
                       filled_contours=True,
                       mask_tidal_flats=True,
                       tidal_flats_threshold=0.01,
                       plot_mesh=True,
                       plot_only_dry_mesh=True,
                       vectors=True,
                       vectors_normalize=True,
                       vectors_scale=30)

            times = [0., 200., 400.]
            for itm, record in enumerate([0, 2, 4]):
                fig_name = 'img/WD{}_{}'.format(int(times[itm]),
                                                res_labels[idx].lower())
                vnv_plot2d('WATER DEPTH', res,
                           record=record,
                           fig_size=(14, 5),
                           xlim=[3000., 12500.],
                           ylim=[2000., 5500.],
                           fig_name=fig_name,
                           filled_contours=True,
                           mask_tidal_flats=True,
                           tidal_flats_threshold=0.01,
                           plot_mesh=True,
                           plot_only_dry_mesh=True)

        #----------------------------------------------------------------------
        # Plot 1d along polylines:
        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list,
            legend_labels=res_labels,
            fig_size=(8, 4),
            record=-1,
            poly=[[4701.18, 4143.10], [4655.5, 4392.10]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam',
            plot_bottom=True)

        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list,
            legend_labels=res_labels,
            fig_size=(8, 4),
            record=-1,
            poly=[[4634.0, 4132.84], [4589.81, 4393.22]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam_amont',
            plot_bottom=True)

        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list,
            legend_labels=res_labels,
            fig_size=(8, 4),
            record=-1,
            poly=[[4884.95, 4161.82], [4846.39, 4362.44]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam_aval',
            plot_bottom=True)

        #----------------------------------------------------------------------
        # Plot 1d along polylines vs time:
        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list[3],
            legend_labels=res_labels[3],
            fig_size=(8, 4),
            record=[0, 1, 2, 3, -1],
            poly=[[4701.18, 4143.10], [4655.5, 4392.10]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam_time',
            plot_bottom=True)

        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list[3],
            legend_labels=res_labels[3],
            fig_size=(8, 4),
            record=[0, 1, 2, 3, -1],
            poly=[[4634.0, 4132.84], [4589.81, 4393.22]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam_amont_time',
            plot_bottom=True)

        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list[3],
            legend_labels=res_labels[3],
            fig_size=(8, 4),
            record=[0, 1, 2, 3, -1],
            poly=[[4884.95, 4161.82], [4846.39, 4362.44]],
            poly_number=[100],
            fig_name='img/WaterDepth_Dam_aval_time',
            plot_bottom=True)
