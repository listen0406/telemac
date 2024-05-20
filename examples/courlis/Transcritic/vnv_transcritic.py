
"""
Validation script for Transcritic
"""
from vvytel.vnv_study import AbstractVnvStudy
#from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of Soni
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['mascaret', 'courlis']

    def _pre(self):
        """
        Defining the studies
        """
        self.add_study('vnv_1', 'mascaret', 'mascaret_courlis.xcas')

    def _check_results(self):
        """
        Post-treatment processes
        """
        # Comparison with reference file
        self.check_epsilons('vnv_1:listing_courlis',
                                'canal2cm_ref.listingcourlis',
                                eps=[1.E-4],
                                masc=True)

    def _post(self):
        """
        Post-treatment processes for longitudinal profile
        """
        from os import path
        import numpy as np
        import matplotlib.pyplot as plt
        from data_manip.formats.mascaret_file import MascaretFile

        reach_id  = 1  # first reach
        
