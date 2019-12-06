
"""
Validation script for test28
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.run_mascaret import create_mascaret_files, run_mascaret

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

        # Test28 transcritical kernel with Boussinesq
        self.add_study('vnv_1',
                       'mascaret',
                       'mascaret.xcas')

        # Test28 transcritical kernel without Boussinesq
        self.add_study('vnv_2',
                       'mascaret',
                       'mascaret2.xcas')



    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot1d_history
        from os import path
        import numpy as np

        # Getting files
        res_vnv_1, _ = self.get_study_res('vnv_1:mascaret.rub')
        res_vnv_2, _ = self.get_study_res('vnv_2:mascaret.rub')
        
        #
        vnv_plot1d_history('Cote de l eau', res_vnv_1, 
            legend_labels='Calcul non hydrostatique', 
            fig_size=(7, 7), 
            points=None, 
            nodes=(560),
            points_labels=None, 
            nodes_labels=None,
            ref_name=None, 
            ref_file=None, 
            ref_label='analytic',
            fig_name='img/water_level',
            xlim=(0, 6), ylim=(-0.22, -0.08),
            x_label='Cote (m)', y_label='Temps (s)',
            markers=False)
