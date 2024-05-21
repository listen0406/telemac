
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
        # Post-treatment processes for longitudinal profile from opt file
        masc_file = MascaretFile(
                path.join(self.get_vnv_working_dir('vnv_1'), 'canal2cm.opt'))
        reach = masc_file.reaches[reach_id]
        x = reach.get_section_pk_list()
        var_pos = masc_file.get_position_var('Cote du fond')
        zini = masc_file.get_values_at_reach(0, reach_id, var_pos)
        zfin = masc_file.get_values_at_reach(-1, reach_id, var_pos)

        # plot
        fig, ax1 = plt.subplots(figsize=(8, 6))
        ax1.plot(x, zini, label='Init', color='black')
        ax1.plot(x, zfin, label='Final', color='blue')
        ax1.set_xlabel('X (m)')
        ax1.set_xlim([9, 12])
        ax1.set_xticks(np.arange(9, 13, 1))
        ax1.set_ylabel('$z$ (m)')
        ax1.set_ylim([0, 0.15])
        ax1.set_yticks(np.arange(0, 0.2, 0.05))
        # evolution
        ax2 = ax1.twinx()
        ax2.plot(x, 100*(zfin - zini), 'r--', label='Evol')
        ax2.set_ylabel('Evolution (cm)')
        ax2.set_ylim([-1, 1])
        ax2.set_yticks(np.arange(-1, 1.1, 0.5))

        # gather all legends
        fig.legend(loc='upper right', bbox_to_anchor=(0.8, 0.8))

        # Showing figure
        fig_name = 'img/final_plong'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close()

        del masc_file
