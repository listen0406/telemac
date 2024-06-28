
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
        self.tags = ['telemac2d']
        self.listing = True

    def _pre(self):
        """
        Defining the studies
        """

        #  scalar mode to generate boundray conditions file
        self.add_study('vnv_0',
                       'telemac2d',
                       't2d_01largeScale.cas')

        # parallel mode generate boundaries
        cas = TelemacCas('t2d_01largeScale.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_01largeScale_par.cas',
                       cas=cas)

        del cas        
        # scalar mode nested run
        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_02smallScale.cas')


        # parallel mode nested run
        cas = TelemacCas('t2d_02smallScale.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_02smallScale_par.cas',
                       cas=cas)

        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison of time series files
        self.check_epsilons('vnv_0:T2DHI1',
                            'obc_t2d_2d.slf',
                            eps=[1.E-4])
        self.check_epsilons('vnv_1:T2DHI1',
                            'obc_t2d_2d.slf',
                            eps=[1.E-4])
        self.check_epsilons('vnv_0:T2DHI1',
                            'vnv_1:T2DHI1',
                            eps=[1.E-4])


        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_2d_small2d.slf',
                            eps=[1.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_2d_small2d.slf',
                            eps=[1.E-2])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_2:T2DRES',
                            'vnv_3:T2DRES',
                            eps=[1.E-2])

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
