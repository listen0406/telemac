
"""
Validation script for littoral
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot_vnv import vnv_plot2d

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac3d','tomawac']

    def _pre(self):
        """
        Defining the studies
        """

        # littoral T2D+TOM scalar mode
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_littoral_neumann.cas')


        # littoral T2D+TOM scalar mode
        cas = TelemacCas('t3d_littoral_nuemann.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_littoral_neumann_par.cas',
                       cas=cas)

        del cas

        

    def _check_results(self):
        """
        Post-treatment processes
        """

                # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DHYD',
                            'f2d_littoral_neumann.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DHYD',
                            'f2d_littoral_neumann.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DHYD',
                            'vnv_2:T3DHYD',
                            eps=[1.E-9])
                            
                # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_littoral_neumann.slf',
                            eps=[1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_littoral_neumann.slf',
                            eps=[1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[1.E-9])                            

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:WACRES',
                            'fom_littoral_neumann.slf',
                            eps=[1.E-9, 361., 1.E-9, 1.E-9, 1.E-9, 1.E-9, 2.E-9, 4.E-9, 1.E-9])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:WACRES',
                            'fom_littoral_neumann.slf',
                            eps=[1.E-9, 361., 1.E-9, 1.E-9, 1.E-9, 1.E-9, 2.E-9, 4.E-9, 1.E-9])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:WACRES',
                            'vnv_2:WACRES',
                            eps=[1.E-9, 361., 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9, 1.E-9])

       

    def _post(self):
        """
        Post-treatment processes
        """
        # Getting files
        vnv_1_T3DHYD = self.get_study_file('vnv_1:T3DHYD')
        res_vnv_1_T3DHYD = TelemacFile(vnv_1_T3DHYD)
        vnv_1_t2dgeo = self.get_study_file('vnv_1:T2DGEO')
        res_vnv_1_t2dgeo = TelemacFile(vnv_1_t2dgeo)

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   fig_size=(9, 4),
                   fig_name='img/fond')


        # Plotting VELOCITY U at -1
        vnv_plot2d('VELOCITY U',
                   res_vnv_1_T3DHYD,
                   record=-1,
                   filled_contours=True,
                   cmap_name="autumn",
                   fig_size=(12, 7),
                   fig_name='img/resultsT2D')
                   
        rec_list =  [?]           
        for irec in enumerate(rec_list):
            fig_name = 'img/resultsT2D'+str(irec))
            vnv_plot2d(\
                'VELOCITY',
                res_vnv_1_T3DHYD,
                var_type='vector',
                record=irec,
                fig_name=fig_name,
                cbar_label='Velocity norm (m/s)',
                filled_contours=True,
                vectors=True,
                vectors_normalize=True,
                vectors_scale=30)                   

        # Closing files
        res_vnv_1_T3DHYD.close()
        res_vnv_1_t2dgeo.close()
