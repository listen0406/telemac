
"""
Validation script for Brush & Wolman configuration 1 (short=6 min)
"""
from vvytel.vnv_study import AbstractVnvStudy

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
        self.add_study('vnv_1', 'mascaret', 'mascaret_courlis_short.xcas')

    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes for longitudinal profile
        """
        from os import path
        import numpy as np
        import matplotlib.pyplot as plt
        from data_manip.formats.mascaret_file import MascaretFile

        # load result
        masc_file = MascaretFile(
                path.join(self.get_vnv_working_dir('vnv_1'), 'res_sedimento.opt'))
        
        time_index = len(masc_file.times)-1
        reach = masc_file.reaches[1]

        # plot
        fig, ax1 = plt.subplots(figsize=(8, 6))
        ax1.set_xlim(9, 13)
        ax1.set_xlabel('Position [m]')
        ax1.set_ylim(0, 0.075)
        ax1.set_ylabel('Cote [m]')
        varnames = ['Cote de l eau', 'Cote du fond']
        for varname in varnames:
            var_pos = masc_file.get_position_var(varname)
            values = masc_file.get_values_at_reach(time_index, 1, var_pos)
            ax1.plot(reach.get_section_pk_list(), values, label='%s' % varname)

        # plot initial bottom
        var_pos = masc_file.get_position_var('Cote du fond')
        values = masc_file.get_values_at_reach(0, 1, var_pos)
        ax1.plot(reach.get_section_pk_list(), values, '--',  color='orange',
                 label='%s' % varname + ' à t0')

        ax1.legend(loc='upper left')
          
        # Showing figure
        fig_name = 'img/BrushWolman_short.png'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name, bbox_inches='tight')
        plt.close()

        del masc_file
