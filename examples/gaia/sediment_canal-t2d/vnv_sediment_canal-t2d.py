
"""
Validation script for sediment_canal-t2d
"""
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
        self.tags = ['telemac2d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # canal scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_sediment_canal.cas')

        # canal parallel mode
        cas = TelemacCas('t2d_sediment_canal.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_sediment_canal_par.cas',
                       cas=cas)
        del cas

        # canal scalar mode
        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_sediment_canal_sedfric.cas')

        # canal parallel mode
        cas = TelemacCas('t2d_sediment_canal_sedfric.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_sediment_canal_sedfric_par.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_sediment_canal.slf',
                            eps=[1.e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_sediment_canal.slf',
                            eps=[1.e-8])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.e-8])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:GAIRES',
                            'gai_ref_sediment_canal.slf',
                            eps=[1.e-14])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:GAIRES',
                            'gai_ref_sediment_canal.slf',
                            eps=[1.e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.e-6])
        
        # Comparison between sequential and parallel run in sediment roughness case.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1.e-9])

        # Comparison between sequential and parallel run in sediment roughness case.
        self.check_epsilons('vnv_3:GAIRES',
                            'vnv_4:GAIRES',
                            eps=[1.e-15])

        # Comparison between cas-file-set friction and corresponding sediment roughness friction.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_3:T2DRES',
                            eps=[1.e-9])

        # Comparison between cas-file-set friction and corresponding sediment roughness friction.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_3:GAIRES',
                            eps=[1.e-9])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        from postel.plot1d import plot1d
        import matplotlib.pyplot as plt
        # Getting files
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        records = [0,1,15,30,45,60]
        #Plotting Horizontal Mesh
        vnv_plot2d('BOTTOM',
                res_vnv_1_t2dres,
                plot_mesh=True,
                fig_size=(10, 3),
                fig_name='img/Mesh')
        for record in records :
            # Plotting horizontal split
            vnv_plot2d('VELOCITY U',
                    res_vnv_1_t2dres,
                    record=record,
                    cbar_label='Velocity (m/s)',
                    filled_contours=True,
                    fig_size=(10, 3),
                    fig_name='img/veloH_step_{0}'.format(record))

            # Plotting horizontal split
            vnv_plot2d('NCOH SEDIMENT1',
                    res_vnv_1_t2dres,
                    record=record,
                    cbar_label='Concentration (g/l)',
                    filled_contours=True,
                    fig_size=(10, 3),
                    fig_name='img/conc_step_{0}'.format(record))

            # Plotting horizontal split
            vnv_plot2d('FREE SURFACE',
                    res_vnv_1_t2dres,
                    record=record,
                    cbar_label='Free surface (m)',
                    filled_contours=True,
                    fig_size=(10, 3),
                    fig_name='img/freeSurfac_step_{0}'.format(record))

        res_vnv_1_t2dres.close()
