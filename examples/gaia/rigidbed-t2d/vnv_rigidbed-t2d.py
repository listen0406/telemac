
"""
Validation script for bump2d
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from math import atan, degrees

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac2d', 'gaia']
        self.walltime = '10:00:00'

    def _pre(self):
        """
        Defining the studies
        """

        # Finite element calculation in serial
        cas = self.add_study('vnv_1',
                       'telemac2d',
                       't2d_Struiksma_FE.cas')


        # Finite element calculation in parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_Struiksma_FE_par.cas',
                       cas=cas)

        del cas
        
        # Finite volume calculation in serial
        cas = self.add_study('vnv_3',
                       'telemac2d',
                       't2d_Struiksma_FV.cas')


        # Finite volume calculation in parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_Struiksma_FV_par.cas',
                       cas=cas)        

    def _check_results(self):
        """
        Post-treatment processes
        """

        self.check_epsilons('vnv_1:GAIRES',
                            'gai_ref_Struiksma_FE.slf',
                            eps=[5e-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:GAIRES',
                            'gai_ref_Struiksma_FE.slf',
                            eps=[1e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.e-3])

        self.check_epsilons('vnv_3:GAIRES',
                            'gai_ref_Struiksma_FV.slf',
                            eps=[5e-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:GAIRES',
                            'gai_ref_Struiksma_FV.slf',
                            eps=[1e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:GAIRES',
                            'vnv_4:GAIRES',
                            eps=[1.e-3])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        from postel.plot2d import plot2d_scalar_filled_contour,plot2d_scalar_contour
        import matplotlib.pyplot as plt
        import numpy as np
        vnv1_t2dres = self.get_study_file('vnv_1:GAIRES')
        res_vnv_1_t2dres = TelemacFile(vnv1_t2dres)

        vnv1_gaires = self.get_study_file('vnv_1:GAIRES')
        res_vnv_1_gaires = TelemacFile(vnv1_gaires)

        # Plotting bottom and rigid bed at record 0 with mesh
        vnv_plot2d('BOTTOM',
                   res_vnv_1_t2dres,
                   record=0,
                   filled_contours=True,
                   plot_mesh=True,
                   fig_size=(9, 7),
                   fig_name='img/bottom')
                   
        vnv_plot2d('RIGID BED',
                   res_vnv_1_t2dres,
                   record=0,
                   filled_contours=True,
                   plot_mesh=False,
                   fig_size=(9, 7),
                   fig_name='img/rigid')                   

#TODO