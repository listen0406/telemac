
"""
Validation script for cohesive erosion
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of cohesive erosion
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
        # erosion cohesive fluvial kernel
        self.add_study('vnv_1',
                       'mascaret',
                       'rezodt.xcas')

        # erosion cohesive fluvial kernel with diffusion
        self.add_study('vnv_2',
                       'mascaret',
                       'rezodt_diff.xcas')

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with reference file
        self.check_epsilons('vnv_1:listing_courlis',
                            'rezodt0_ref.listingcourlis',
                            eps=[1.E-15],
                            masc=True)

        # Comparison with reference file
        self.check_epsilons('vnv_2:listing_courlis',
                            'rezodt_diff_ref.listingcourlis',
                            eps=[1.E-15],
                            masc=True)


    def _post(self):
        """
        Post-treatment processes
        """
        import matplotlib.pyplot as plt
        from data_manip.formats.mascaret_file import MascaretFile
        from postel.plot1d import plot1d
        from math import exp

        # Selection to display
        masc_file, _ = self.get_study_res('vnv_1:test_2.listingcourlis', 'mascaret')
        varnames = ['Concentration en vase']
        reach_id = 1  # first reach

        time_index = -1  # first frame
        reach = masc_file.reaches[reach_id]

        fig, ax = plt.subplots(figsize=(5, 4))

        sol = []
        Rh = 225. / ( 2 * 4.5 + 50)
        tau = 1000. * 9.81 * 0.222
        tau = tau / ( 85 * 85 * Rh ** (4. / 3.))
        fluer = ( tau / 0.01 - 1.)
        alpha = 0.01 * fluer * 1500.
        for x in reach.get_section_pk_list():
            sol.append(alpha * x / 1500. )

        for varname in varnames:
            var_pos = masc_file.get_position_var(varname)
            values = masc_file.get_values_at_reach(time_index, reach_id, var_pos)
            plot1d(ax,
                   reach.get_section_pk_list(),
                   values,
                   plot_label='Simulation',
                   x_label='Concentration (g/l)',
                   y_label='Cote (m)')
            plot1d(ax,
                   reach.get_section_pk_list(),
                   sol,
                   plot_label='Solution analytique',
                   x_label='Concentration (g/l)',
                   y_label='Cote (m)')

        # Displaying legend
        ax.legend()

        # Showing figure
        fig_name = 'img/profile_conc'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)

        plt.close()

        # Selection to display
        masc_file, _ = self.get_study_res('vnv_2:test_2.listingcourlis', 'mascaret')
        varnames = ['Concentration en vase']
        reach_id = 1  # first reach

        time_index = -1  # first frame
        reach = masc_file.reaches[reach_id]

        fig, ax = plt.subplots(figsize=(5, 4))

        cpt = 0
        Pe = 1.
        for x in reach.get_section_pk_list():
            sol[cpt] = sol[cpt] + alpha * ( exp(-Pe) - exp( -Pe * ( 1. - x / 1500. ))) / Pe
            cpt += 1

        for varname in varnames:
            var_pos = masc_file.get_position_var(varname)
            values = masc_file.get_values_at_reach(time_index, reach_id, var_pos)
            plot1d(ax,
                   reach.get_section_pk_list(),
                   values,
                   plot_label='Simulation',
                   x_label='Concentration (g/l)',
                   y_label='Cote (m)')
            plot1d(ax,
                   reach.get_section_pk_list(),
                   sol,
                   plot_label='Solution analytique',
                   x_label='Concentration (g/l)',
                   y_label='Cote (m)')

        # Displaying legend
        ax.legend()

        # Showing figure
        fig_name = 'img/profile_conc_diff'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)

        plt.close()
