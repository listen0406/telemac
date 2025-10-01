
"""
Validation script for test "gate in transcritical kernel"
"""
from os import path

import matplotlib.pyplot as plt
import numpy as np

from postel.plot1d import plot1d
from vvytel.vnv_study import AbstractVnvStudy


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 0
        self.tags = ['mascaret']

    def _pre(self):
        """
        Defining the studies
        """

        # Test free weir flow
        self.add_study('vnv_1',
                       'mascaret',
                       'test_mascaret1.xcas')

        # Test drowned weir flow
        self.add_study('vnv_2',
                       'mascaret',
                       'test_mascaret2.xcas')

        # Test free orifice flow
        self.add_study('vnv_3',
                       'mascaret',
                       'test_mascaret3.xcas')
        
        # Test drowned orifice flow
        self.add_study('vnv_4',
                       'mascaret',
                       'test_mascaret4.xcas')

    def _check_results(self):
        """
        Comparison with reference file
        """
        self.check_epsilons('vnv_1:res',
                            'ref/result1_ref.opt',
                            eps=[1.E-3],
                            masc=True)

        self.check_epsilons('vnv_2:res',
                            'ref/result2_ref.opt',
                            eps=[1.E-3],
                            masc=True)

        self.check_epsilons('vnv_3:res',
                            'ref/result3_ref.opt',
                            eps=[1.E-3],
                            masc=True)
    
        self.check_epsilons('vnv_4:res',
                            'ref/result4_ref.opt',
                            eps=[1.E-3],
                            masc=True)

    def _post(self):
        """
        Post-treatment processes
        """
        pass