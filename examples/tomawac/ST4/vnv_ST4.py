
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
                       'showex.cas')


        # shoal parallel mode
        cas = TelemacCas('showex.cas', get_dico('tomawac'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'tomawac',
                       'showex_par.cas',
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
        vnv_plot2d('',
                   res_vnv_1_wacgeo,
                   plot_mesh=True,
                   annotate_bnd=True,
                   aspect_ratio='equal',
#                   fig_size=(10, 3),
                   fig_name='img/mesh')



        # Plotting WAVE HEIGHT HM0 at -1
        vnv_plot2d('WAVE HEIGHT HM0',
                   res_vnv_1_wacres,
                   record=-1,
                   filled_contours=True,
#                   fig_size=(10, 3),
                   aspect_ratio='equal',
                   cbar_label='WAVE HEIGHT HM0 (m)',
                   fig_name='img/results')


        # Closing files
        res_vnv_1_wacres.close()
        res_vnv_1_wacgeo.close()
