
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
        self.rank = 4
        self.tags = ['courlis']

    def _pre(self):
        """
        Defining the studies
        """
        self.add_study('vnv_2', 'mascaret', 'mascaret_courlis_2h40.xcas')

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

        # load exp results
        exp_start = np.genfromtxt('exp_results_start.txt')
        exp_end = np.genfromtxt('exp_results_end.txt')

        # load result
        masc_file = MascaretFile(
                path.join(self.get_vnv_working_dir('vnv_2'), 'res_sedimento.opt'))

        time_index = len(masc_file.times)-1
        reach = masc_file.reaches[1]

        # plot bottom
        fig, ax1 = plt.subplots(figsize=(16, 8))
        ax1.set_title('Mascaret time = %.2f min' %(masc_file.times[time_index]/60))
        ax1.set_xlim(0, 16)
        ax1.set_xlabel('Position [m]')
        ax1.set_ylim(0, 0.075)
        ax1.set_ylabel('Z [m]')
        varnames = ['Cote de l eau', 'Cote du fond']
        varlegend = ['$Z_{water}$', '$Z_{bottom}$']
        for vari in range(2):
            var_pos = masc_file.get_position_var(varnames[vari])
            values = masc_file.get_values_at_reach(time_index, 1, var_pos)
            ax1.plot(reach.get_section_pk_list(), values, label=varlegend[vari])

        # plot initial bottom
        var_pos = masc_file.get_position_var('Cote du fond')
        values = masc_file.get_values_at_reach(0, 1, var_pos)
        ax1.plot(reach.get_section_pk_list(), values, '--',  color='orange',
                 label='$Z_{bottom, init}$')

        #plot experimental results
        ax1.plot(exp_start[:,0], exp_start[:,1]-0.619, '+--',  color='green',
               label='$Z_{bottom, exp}$ t = 0')
        ax1.plot(exp_end[:,0], exp_end[:,1]-0.619, 'x-',  color='green',
               label='$Z_{bottom, exp}$ t = 2h40')
        
        ax1.legend(loc='upper left')
        
        # Showing figure
        fig_name = 'img/BrushWolman_2h40.png'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name, bbox_inches='tight')
        plt.close()

        del masc_file
