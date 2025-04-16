"""
Validation script for thacker (planar surface in a paraboloid)
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for verification of thacker (planar surface in a paraboloid)

    """
    def _init(self):
        """
        Defining general parameters
        """
        self.rank = 4
        self.tags = ['telemac2d','gaia']

    def _pre(self):
        """
        Defining the studies
        """
        # sediment bowl scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_sediment_bowl.cas')
        # sediment bowl parallel mode
        cas = TelemacCas('t2d_sediment_bowl.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_sediment_bowl_par.cas',
                       cas=cas)
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_sediment_bowl_NCO.slf',
                            eps=[1.e-5])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_sediment_bowl_NCO.slf',
                            eps=[1.e-5])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.e-5])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:GAIRES',
                            'gai_ref_sediment_bowl_NCO.slf',
                            eps=[1.e-7])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:GAIRES',
                            'gai_ref_sediment_bowl_NCO.slf',
                            eps=[1.e-7])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.e-7])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot1d_polylines, vnv_plot3d, vnv_plot2d

        # Load all results as a list:
        res_list, res_labels = self.get_study_res(module='T2D') #whitelist=['seq'] sert à ne garder que certains résultats
        geom_res, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)
        #======================================================================
        # DESCRIPTION PLOTS:
        #
        A = 1.0
        # Plot 2d mesh and boundaries:
        vnv_plot2d(\
            'BOTTOM',
            geom_res,
            record=0,
            fig_size=(6, 6),
            x_factor=1./A, y_factor=1./A,
            x_label='x/a', y_label='y/a',
            fig_name="img/sediment_bowl_mesh",
            annotate_bnd=True,
            plot_mesh=True)

        # Plot 3d bathymetry:
        first_res = res_list[0]
        vnv_plot3d(\
            'BOTTOM',
            first_res,
            record=0,
            fig_size=(8, 6),
            fig_name="img/sediment_bowl_bathy")
        #======================================================================
        # FIRST OBSERVATION OF NERD RESULTS:
        #
        # One record every 0.5s i.e. record=9 ~ t=T
        records = [0,3,6]
        time_labels = ['0', '$T$/2', '$T$']
        for idres, res in enumerate(res_list):
            for idx, record in enumerate(records):
                time_label = '$t$ = '+ time_labels[idx]
	        # Plot water depth at different times.
                vnv_plot1d_polylines(\
                    'FREE SURFACE',
                    res,
                    record=record,
                    fig_size=(6, 5),
                    fig_name = "img/sediment_bowl_free_surface_configuration_{}_time{}".format(res_labels[idres].lower(),record),
                    x_label='x(m)', y_label='z(m)',
                    fig_title=time_label,
                    plot_bottom= True)
                # Plotting bed elevation
                vnv_plot1d_polylines(\
                    'BOTTOM',
                    res,
                    record=record,
                    fig_size=(6, 5),
            	    fig_name = "img/sediment_bowl_bottom_configuration_{}_time{}".format(res_labels[idres].lower(),record),
            	    x_label='x(m)', y_label='z(m)',
                    fig_title=time_label,
                    plot_bottom= True)
        # Delete results
        for res in res_list:
            res.close()
