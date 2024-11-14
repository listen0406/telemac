
"""
Validation script for waq2d_biomas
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
        self.rank = 4
        self.tags = ['telemac2d', 'waqtel', 'fv']

    def _pre(self):
        """
        Defining the studies
        """

        # water quality- dissolved biomas process
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_waq_biomas_fv.cas')


        # water quality- dissolved biomas process
        cas = TelemacCas('t2d_waq_biomas_fv.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_waq_biomas_fv_par.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_waq_biomas_fv.slf',
                            eps=[1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_waq_biomas_fv.slf',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-15])


    def _post(self):
        """
        Post-treatment processes
        """

        import matplotlib.pyplot as plt
        from postel.plot1d import plot1d

        # Getting files
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res = TelemacFile(vnv_1_t2dres)


        #----------------------------------------------------------------------
        # Comparison of tracers (1D slice):

        # Getting array of time values from file
        times = res.times/3600.

        # List of points we want to display
        points = [[0., 0.]]

        # Getting tracer values over time for each point of extraction
        data1 = res.get_timeseries_on_points('PHYTO BIOMASS', points)
        data2 = res.get_timeseries_on_points('DISSOLVED PO4', points)
        data3 = res.get_timeseries_on_points('POR NON ASSIM', points)
        data4 = res.get_timeseries_on_points('DISSOLVED NO3', points)
        data5 = res.get_timeseries_on_points('NOR NON ASSIM', points)

        #Initialising figure
        _, axe = plt.subplots(figsize=(10, 5))

        # for each plot adding a history plot with a label node_(law)
        plot1d(axe, times, data1[0, :],
               x_label='$t$ (h)',
               y_label='tracer concentration',
               plot_label=r'PHY in $\mu$g/l')

        # for each plot adding a history plot with a label node_(law)
        plot1d(axe, times, data2[0, :],
               x_label='$t$ (h)',
               y_label='tracer concentration',
               plot_label='Dissolved PO$_4$ in mg/l')

        # for each plot adding a history plot with a label node_(law)
        plot1d(axe, times, data3[0, :],
               x_label='$t$ (h)',
               y_label='tracer concentration',
               plot_label='Non assimilated POR in mg/l')

        # for each plot adding a history plot with a label node_(law)
        plot1d(axe, times, data4[0, :],
               x_label='$t$ (h)',
               y_label='tracer concentration',
               plot_label='Dissolved NO$_3$ in mg/l')

        # for each plot adding a history plot with a label node_(law)
        plot1d(axe, times, data5[0, :],
               x_label='$t$ (h)',
               y_label='tracer concentration',
               plot_label='Non assimilated NOR in mg/l')

        # Displaying legend
        axe.legend()

        fig_name = 'img/res_tracers_fv'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        res.close()
