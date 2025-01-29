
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
        self.tags = ['courlis']

    def _pre(self):
        """
        Defining the studies
        """
        self.add_study('vnv_1', 'mascaret', 'mascaret_courlis_2min.xcas')

    def _check_results(self):
        """
        Post-treatment processes
        """
        # Comparison with reference file
        self.check_epsilons('vnv_1:listing_courlis', 'ref.listingcourlis', eps=[1.E-4], masc=True)
        
    def _post(self):
        """
        Post-treatment processes for longitudinal profile
        """
        from os import path
        import matplotlib.pyplot as plt
        from data_manip.formats.mascaret_file import MascaretFile

        # load result
        masc_file = MascaretFile(
                path.join(self.get_vnv_working_dir('vnv_1'), 'res_sedimento.opt'))

        courlis_file = MascaretFile(path.join(self.get_vnv_working_dir('vnv_1'), 'res_sedimento.listingcourlis'))

        time_index = len(masc_file.times)-1
        reach = masc_file.reaches[1]

        # plot bottom
        fig, ax1 = plt.subplots(figsize=(8, 8))
        ax1.set_title('Mascaret time = %.2f min / Courlis time = %.2f min' %(masc_file.times[time_index]/60, courlis_file.times[time_index]/60))
        ax1.set_xlim(9, 13)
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
        ax1.legend(loc='upper left')

        # plot concentatrion
        ax2 = ax1.twinx()
        ax2.set_ylabel('Concentration [g/L]')
        varname = 'Concentration en sable'
        var_pos = courlis_file.get_position_var(varname)
        Cs = courlis_file.get_values_at_reach(time_index, 1, var_pos)
        ax2.plot(reach.get_section_pk_list(), Cs, label='Sediment concentration', color='k')
        
        varname = 'Concentration dequilibre moy'
        var_pos = courlis_file.get_position_var(varname)
        Ceq = courlis_file.get_values_at_reach(time_index, 1, var_pos) 
        ax2.plot(reach.get_section_pk_list(), Ceq, label='Mean equilibrium concentration',
                  color='k', linestyle='dashdot')
        ax2.set_ylim(0,10)
        ax2.fill_between(reach.get_section_pk_list(), Cs, Ceq, where=(Cs>Ceq),
                          color='g', interpolate=True, alpha=0.3)
        ax2.fill_between(reach.get_section_pk_list(), Cs, Ceq, where=(Cs<Ceq),
                          color='r', interpolate=True, alpha=0.3)
        ax2.legend(loc='upper right')

        # Showing figure
        fig_name = 'img/BrushWolman_2min.png'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name, bbox_inches='tight')
        plt.close()

        del masc_file
