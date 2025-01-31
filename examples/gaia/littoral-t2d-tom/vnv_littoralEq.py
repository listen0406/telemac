
"""
Validation script for littoral
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot_vnv import vnv_plot2d

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d', 'tomawac', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # littoral T2D+TOM+GAI scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_littoral_BL04.cas')


        # littoral T2D+TOM+GAI scalar mode
        cas = TelemacCas('t2d_littoral_BL04.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_littoral_par.cas',
                       cas=cas)

        del cas

)        # littoral T2D+TOM+GAI scalar mode
        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_littoral_BL11.cas')


        # littoral T2D+TOM+GAI scalar mode
        cas = TelemacCas('t2d_littoral_BL11.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_littoral_par.cas',
                       cas=cas)

        del cas
        
        # littoral T2D+TOM+GAI scalar mode
        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_littoral_BL12.cas')


        # littoral T2D+TOM+GAI scalar mode
        cas = TelemacCas('t2d_littoral_BL12.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_littoral_par.cas',
                       cas=cas)  

        del cas                       

        # littoral T2D+TOM+GAI scalar mode
        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_littoral_BL70.cas')


        # littoral T2D+TOM+GAI scalar mode
        cas = TelemacCas('t2d_littoral_BL70.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_littoral_par.cas',
                       cas=cas)                       
        
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:GAIRES',
                            'gai_ref_littoral_BL04.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:GAIRES',
                            'gai_ref_littoral_BL04.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_littoral_BL04.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_littoral_BL04.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:GAIRES',
                            'gai_ref_littoral_BL11.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:GAIRES',
                            'gai_ref_littoral_BL11.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:GAIRES',
                            'vnv_4:GAIRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_littoral_BL11.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T2DRES',
                            'f2d_littoral_BL11.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:GAIRES',
                            'gai_ref_littoral_BL12.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:GAIRES',
                            'gai_ref_littoral_BL12.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:GAIRES',
                            'vnv_6:GAIRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T2DRES',
                            'f2d_littoral_BL12.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:T2DRES',
                            'f2d_littoral_BL12.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[1.E-9])
                            
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_7:GAIRES',
                            'gai_ref_littoral_BL70.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_8:GAIRES',
                            'gai_ref_littoral_BL70.slf',
                            eps=[1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9,\
                                 2.e-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_7:GAIRES',
                            'vnv_8:GAIRES',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_7:T2DRES',
                            'f2d_littoral_BL70.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_8:T2DRES',
                            'f2d_littoral_BL70.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_7:T2DRES',
                            'vnv_8:T2DRES',
                            eps=[1.E-9])                            





    def _post(self):
        """
        Post-treatment processes
        """
        # Getting files
        vnv_1_gaires = self.get_study_file('vnv_1:GAIRES')
        res_vnv_1_gaires = TelemacFile(vnv_1_gaires)

        vnv_3_gaires = self.get_study_file('vnv_3:GAIRES')
        res_vnv_1_gaires = TelemacFile(vnv_1_gaires)

        vnv_5_gaires = self.get_study_file('vnv_5:GAIRES')
        res_vnv_1_gaires = TelemacFile(vnv_1_gaires)

        vnv_7_gaires = self.get_study_file('vnv_7:GAIRES')
        res_vnv_1_gaires = TelemacFile(vnv_1_gaires)

        # Plotting SOLID DISCHARGE at -1
        vnv_plot2d('SOLID DISCHARGE',
                   res_vnv_1_gaires,
                   record=-1,
                   filled_contours=True,
                   cmap_name="copper",
                   fig_size=(12, 7),
                   fig_name='img/resultsGAI04')

        vnv_plot2d('SOLID DISCHARGE',
                   res_vnv_3_gaires,
                   record=-1,
                   filled_contours=True,
                   cmap_name="copper",
                   fig_size=(12, 7),
                   fig_name='img/resultsGAI11')

        vnv_plot2d('SOLID DISCHARGE',
                   res_vnv_5_gaires,
                   record=-1,
                   filled_contours=True,
                   cmap_name="copper",
                   fig_size=(12, 7),
                   fig_name='img/resultsGAI12')

        vnv_plot2d('SOLID DISCHARGE',
                   res_vnv_7_gaires,
                   record=-1,
                   filled_contours=True,
                   cmap_name="copper",
                   fig_size=(12, 7),
                   fig_name='img/resultsGAI70')



        # Closing files
        res_vnv_1_gaires.close()
        res_vnv_3_gaires.close()
        res_vnv_5_gaires.close()
        res_vnv_7_gaires.close()        
