
"""
Validation script for ritter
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

        # ritter scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_ritter.cas')

        # ritter scalar mode
        cas = TelemacCas('t2d_ritter.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_ritter_par.cas',
                       cas=cas)
        del cas

        # ritter scalar mode
        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_ritter_FE.cas')


        # ritter scalar mode
        cas = TelemacCas('t2d_ritter_FE.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_ritter_FE_par.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_ritter.slf',
                            eps=[1e4, 1e4, 1e-6, 4e-3, 1e-6, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_ritter.slf',
                            eps=[1e4, 1e4, 1e-6, 4e-3, 1e-6, 1e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1e4, 1e4, 1e-6, 1e-6, 1e-6, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_ritter_FE.slf',
                            eps=[1e4, 1e4, 1e-5, 1e-6, 1e-6, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T2DRES',
                            'f2d_ritter_FE.slf',
                            eps=[1e4, 1e4, 0.1, 0.5, 0.02, 0.03])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1e4, 1e4, 0.1, 0.5, 0.02, 0.03])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_1:T2DRES',
                            eps=[1e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_2:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_3:T2DRES',
                            eps=[1e-2])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_4:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1e-2])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines
        # Getting files
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        # Plotting mesh
        vnv_plot2d('WATER DEPTH',
            res_vnv_1_t2dres,
            record=0,
            fig_size=(15, 3),
            fig_name="img/Meshritter",
            filled_contours=True,
            plot_mesh=True)

        # Plotting initial WATER DEPTH
        vnv_plot1d_polylines('WATER DEPTH',
                res_vnv_1_t2dres,
                'initial water depth',
                poly=[[0, 0], [15, 0]],
                record=0,
                fig_size=(12, 5),
                fig_name='img/ritter_ini')

        # Plotting final WATER DEPTH
        vnv_plot1d_polylines('WATER DEPTH',
                res_vnv_1_t2dres,
                'initial water depth',
                ref_name='VARIABLE 23',
                poly=[[0, 0], [15, 0]],
                record=-1,
                fig_size=(12, 5),
                fig_name='img/ritterFV')

        vnv_3_t2dres = self.get_study_file('vnv_3:T2DRES')
        res_vnv_3_t2dres = TelemacFile(vnv_3_t2dres)

        # Plotting final WATER DEPTH for FE
        vnv_plot1d_polylines('WATER DEPTH',
                res_vnv_3_t2dres,
                'initial water depth',
                ref_name='VARIABLE 23',
                poly=[[0, 0], [15, 0]],
                record=-1,
                fig_size=(12, 5),
                fig_name='img/ritterFE')

        # Closing files
        del res_vnv_1_t2dres
        del res_vnv_3_t2dres
