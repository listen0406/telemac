
"""
Validation script for gouttedo
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of Thompson
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 3
        self.tags = ['telemac2d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # WC2003 T2D+GAI scalar mode
        self.add_study('vnv_WC_1',
                       'telemac2d',
                       't2d_WC2003_J27_7CL.cas')


        # WC2003 T2D+GAI parallel mode
        cas = TelemacCas('t2d_WC2003_J27_7CL.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_WC_2',
                       'telemac2d',
                       't2d_WC2003_J27_7CL.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_WC_1:GAIRES',
                            'r2d_GAIA_ref_WC_7CL.slf',
                            eps=[1.e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_WC_2:GAIRES',
                            'r2d_GAIA_ref_WC_7CL.slf',
                            eps=[1.e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_WC_1:GAIRES',
                            'vnv_WC_2:GAIRES',
                            eps=[1.e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_WC_1:T2DRES',
                            'r2d_T2D_ref_WC_7CL.slf',
                            eps=[1.e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_WC_2:T2DRES',
                            'r2d_T2D_ref_WC_7CL.slf',
                            eps=[1.e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_WC_1:T2DRES',
                            'vnv_WC_2:T2DRES',
                            eps=[1.e-6])


    def _post(self):
        """
        Post-treatment processes
        """
        from data_manip.extraction.telemac_file import TelemacFile
        import numpy as np
        import os
        import pandas as pd
        # read final results
        res = TelemacFile(self.get_study_file('vnv_WC_1:GAIRES'))

        line = [np.array([2.817, 0.3]),np.array([2.817, -0.3])]
        line_num = [30]
        
        # simulation using Wilcock&Crowe + 7 classes
        nb_sediment_class = 7
        d_sediment_class = [0.0004,0.001,0.002,0.0055,0.014,0.038,0.08] # [m]
        f_sediment_class = [0.07,0.07,0.06,0.4,0.3,0.1,0.0] # bed surface GSD [-]

        # simulation using vanRijn + 6 classes
        #nb_sediment_class = 6
        #d_sediment_class = [0.0004,0.0014,0.0055,0.014,0.038,0.054] # [m]
        #f_sediment_class = [0.002,0.215,0.245,0.216,0.29,0.032] # Bulk bed GSD [-]
        
        line_selected = line

        qs_final = []

        for i in range(1,nb_sediment_class+1):
            _, _, qs_c_tmp = res.get_timeseries_on_polyline(f'QS CLASS {i}',line,line_num)# [kg/m/s] for GAIA
            qs_final.append(qs_c_tmp[:,-1].mean()) # [kg/m/s] for GAIA  

        f_qs = qs_final/np.sum(qs_final)
        df_GSD = pd.DataFrame({'d [m]':d_sediment_class,
                               'qs [kg/m/s]':qs_final,
                               'Fraction bed surface [-]':f_sediment_class,
                               'Fraction transport [-]':f_qs})
        df_GSD.to_excel(os.path.join(os.getcwd(), 'GSD_simu_WC.xlsx'),index=False)            

