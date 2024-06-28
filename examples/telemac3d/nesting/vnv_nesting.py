
"""
Validation script for donau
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
        self.rank = 2
        self.tags = ['telemac3d']
        self.listing = True

    def _pre(self):
        """
        Defining the studies
        """

        #  scalar mode to generate boundray conditions file
        self.add_study('vnv_0',
                       'telemac3d',
                       't3d_01largeScale.cas')

        cas = TelemacCas('t3d_01largeScale.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_01largeScale_par.cas',
                       cas=cas)
        
        del cas        
        
        # scalar mode nested run 2dd boundaries
        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_02smallScale_2dObc.cas')


        # parallel mode nested run
        cas = TelemacCas('t3d_02smallScale_2dObc.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_3',
                       'telemac3d',
                       't3d_02smallScale_2dObc_par.cas',
                       cas=cas)

        del cas
        
        # scalar mode nested run 3d boundaries
        self.add_study('vnv_4',
                       'telemac3d',
                       't3d_02smallScale_3dObc.cas')


        # parallel mode nested run
        cas = TelemacCas('t3d_02smallScale_3dObc.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_5',
                       'telemac3d',
                       't3d_02smallScale_3dObc_par.cas',
                       cas=cas)

        del cas        


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_0:T3DHI2',
                            'obc_t3d_2d.slf',
                            eps=[1.E-3])
        self.check_epsilons('vnv_0:T3DHI3',
                            'obc_t3d_3d.slf',
                            eps=[1.E-3])
        self.check_epsilons('vnv_1:T3DHI2',     
                            'obc_t3d_2d.slf',
                            eps=[1.E-3])
        self.check_epsilons('vnv_1:T3DHI3',
                            'obc_t3d_3d.slf',
                            eps=[1.E-3])                            
        self.check_epsilons('vnv_0:T3DHI2',
                            'vnv_1:T3DHI2',
                            eps=[1.E-3])
        self.check_epsilons('vnv_0:T3DHI3',
                            'vnv_1:T3DHI3',
                            eps=[1.E-3])                            


        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_3d_small2d.slf',
                            eps=[1.E-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T3DRES',
                            'f3d_3d_small2d.slf',
                            eps=[1.E-4])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_2:T3DRES',
                            'vnv_3:T3DRES',
                            eps=[1.E-4])
                            

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T3DRES',
                            'f3d_3d_small3d.slf',
                            eps=[1.E-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T3DRES',
                            'f3d_3d_small3d.slf',
                            eps=[1.E-4])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_4:T3DRES',
                            'vnv_5:T3DRES',
                            eps=[1.E-4])                            

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines
        import numpy as np
        from data_manip.computation.polyline_integrals import flux_2d
        from postel.plot1d import plot1d
        import matplotlib.pyplot as plt
        from postel.parser_output import get_latest_output_files
        from postel.parser_output import OutputFileData
        import re
# TODO
