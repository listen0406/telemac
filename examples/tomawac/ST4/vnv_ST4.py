
"""
Validation script for reflection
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
        self.rank = 0
        self.tags = ['tomawac', 'med']

    def _pre(self):
        """
        Defining the studies
        """

        # shoal scalar mode
        self.add_study('vnv_1',
                       'tomawac',
                       'tom_st4.cas')


        # shoal parallel mode
        cas = TelemacCas('tom_st4.cas', get_dico('tomawac'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'tomawac',
                       'tom_st4_par.cas',
                       cas=cas)

    
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:WACRES',
                            'fom_resu.res',
                            eps=[1e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:WACRES',
                            'fom_resu.res',
                            eps=[1e-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:WACRES',
                            'vnv_2:WACRES',
                            eps=[1e-9])
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:WACLEO',
                            'fom_spe.res',
                            eps=[1e-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:WACLEO',
                            'fom_spe.res',
                            eps=[1e-9])
        

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        from postel.plot_actions import plot1d
        import matplotlib.pyplot as plt
                # Getting files
        vnv_1_wacres = self.get_study_file('vnv_1:WACRES')
        res_vnv_1_wacres = TelemacFile(vnv_1_wacres)
        vnv_1_wacgeo = self.get_study_file('vnv_1:WACGEO')
        bnd_wacgeo = self.get_study_file('vnv_1:WACCLI')
        res_vnv_1_wacgeo = TelemacFile(vnv_1_wacgeo,bnd_file=bnd_wacgeo)
 
        #Plotting mesh
        vnv_plot2d('BOTTOM',
                   res_vnv_1_wacgeo,
                   cbar_label='Bottom (m)',
                   filled_contours=True,
                   plot_mesh=True,
                   fig_name='img/mesh')

        # Plotting WAVE HEIGHT HM0 at -1
        vnv_plot2d('WAVE HEIGHT HM0',
                   res_vnv_1_wacres,
                   record=-1,
                   filled_contours=True,
                   aspect_ratio='equal',
                   cbar_label='WAVE HEIGHT HM0 (m)',
                   fig_name='img/results')

        # Closing files
        res_vnv_1_wacres.close()
        res_vnv_1_wacgeo.close()
        vnv_1_wacleo = self.get_study_file('vnv_1:WACLEO')
        spe = TelemacFile(vnv_1_wacleo)
        points = spe.get_list_spectrum_points()

        record = -1

        # Plotting F01 PT2D000101 at -1
        fig, axe = plt.subplots(figsize=(7, 7))

        # Adding plot of spectrum for each point
        for point in points:
            # Getting list of frequencies and spectrum value
            freq, spectrum = spe.get_spectrum(point, record)
            # Plotting it
            plot1d(axe, freq, spectrum,
                   plot_label='point {:04d}'.format(point),
                   x_label='Frequencies',
                   y_label='Spectrum')

        axe.legend()

        fig_name="img/spectrum"
        print(" "*8+"~> Plotting "+fig_name)
        plt.savefig(fig_name)
        plt.close('all')
