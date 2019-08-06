
"""
Validation script for stoker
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
        self.rank = 0
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # ruptmoui scalar mode
        self.add_study('vnv_stoker_1',
                       'telemac2d',
                       't2d_stoker.cas')


        # ruptmoui scalar mode
        cas = TelemacCas('t2d_stoker.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_stoker_2',
                       'telemac2d',
                       't2d_stoker_par.cas',
                       cas=cas)
        del cas

        # ruptmoui scalar mode
        cas = TelemacCas('t2d_stokerCarac.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_stoker_3',
                       'telemac2d',
                       't2d_stokerCarac_par.cas',
                       cas=cas)
        del cas

        # ruptmoui scalar mode
        cas = TelemacCas('t2d_stokerFE.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_stoker_4',
                       'telemac2d',
                       't2d_stokerFE_par.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_stoker_1:T2DRES',
                            'f2d_stoker.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 1e-6, 0.01, 2e-6, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_stoker_1:T2DRES',
                            'vnv_stoker_2:T2DRES',
                            eps=[2e-5, 2e-5, 5e-6, 1e-6, 5e-6, 0.4, 5e-5, 0.002])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_stoker_1:T2DRES',
                            'vnv_stoker_1:T2DRES',
                            eps=[1e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_stoker_3:T2DRES',
                            'vnv_stoker_3:T2DRES',
                            eps=[1e-2])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_stoker_4:T2DRES',
                            'vnv_stoker_4:T2DRES',
                            eps=[2e-3])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot1d_polylines, vnv_plot2d
        # Getting files
        vnv_stoker_1_t2dgeo = self.get_study_file('vnv_stoker_1:T2DGEO')
        vnv_stoker_1_t2dres = self.get_study_file('vnv_stoker_1:T2DRES')
        vnv_stoker_3_t2dres = self.get_study_file('vnv_stoker_3:T2DRES')
        vnv_stoker_4_t2dres = self.get_study_file('vnv_stoker_4:T2DRES')

        res_vnv_stoker_1_t2dgeo = TelemacFile(vnv_stoker_1_t2dgeo)
        res_vnv_stoker_1_t2dres = TelemacFile(vnv_stoker_1_t2dres)
        res_vnv_stoker_3_t2dres = TelemacFile(vnv_stoker_3_t2dres)
        res_vnv_stoker_4_t2dres = TelemacFile(vnv_stoker_4_t2dres)

        # Plotting WATER DEPTH over polyline over records 0
        vnv_plot1d_polylines(\
                'WATER DEPTH',
                res_vnv_stoker_1_t2dres,
                'initial water depth',
                poly=[[0, 0], [15, 0]],
                record=0,
                fig_size=(12, 5),
                fig_name='img/Stoker_ini')

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_stoker_1_t2dgeo,
                   plot_mesh=True,
                   fig_size=(15, 3),
                   fig_name='img/Mesh')

        # Plotting WATER DEPTH at -1
        vnv_plot2d('WATER DEPTH',
                   res_vnv_stoker_1_t2dres,
                   record=-1,
                   filled_contours=True,
                   fig_size=(15, 3),
                   fig_name='img/WaterDepth_tf')

        # Plotting VELOCITY U at -1
        vnv_plot2d('VELOCITY U',
                   res_vnv_stoker_1_t2dres,
                   record=-1,
                   filled_contours=True,
                   fig_size=(15, 3),
                   fig_name='img/VelocityU_tf')

        # Plotting VELOCITY V at -1
        vnv_plot2d('VELOCITY V',
                   res_vnv_stoker_1_t2dres,
                   record=-1,
                   filled_contours=True,
                   fig_size=(15, 3),
                   fig_name='img/VelocityV_tf')

        # Plotting WATER DEPTH at 5
        vnv_plot2d('WATER DEPTH',
                   res_vnv_stoker_1_t2dres,
                   record=5,
                   filled_contours=True,
                   fig_size=(15, 3),
                   fig_name='img/WaterDepth_t5')

        # Plotting WATER DEPTH in slice plane (FV)
        vnv_plot1d_polylines(\
                'WATER DEPTH',
                res_vnv_stoker_1_t2dres,
                'FV water depth',
                ref_name='EXACT HEIGHT',
                poly=[[0, 0], [15, 0]],
                record=-1,
                fig_size=(12, 5),
                fig_name='img/Stoker_FV')

        # Plotting WATER DEPTH in slice plane (Charac)
        vnv_plot1d_polylines(\
                'WATER DEPTH',
                res_vnv_stoker_3_t2dres,
                'CHAR water depth',
                ref_name='EXACT HEIGHT',
                poly=[[0, 0], [15, 0]],
                record=-1,
                fig_size=(12, 5),
                fig_name='img/Stoker_Carac')

        # Plotting WATER DEPTH in slice plane (FE)
        vnv_plot1d_polylines(\
                'WATER DEPTH',
                res_vnv_stoker_4_t2dres,
                'FE water depth',
                ref_name='EXACT HEIGHT',
                poly=[[0, 0], [15, 0]],
                record=-1,
                fig_size=(12, 5),
                fig_name='img/Stoker_FE')

        # Closing files
        del res_vnv_stoker_1_t2dres
        del res_vnv_stoker_1_t2dgeo
