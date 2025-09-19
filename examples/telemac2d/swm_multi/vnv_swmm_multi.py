
"""
Validation script for SWMM: Single manhole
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
        self.rank = 1
        self.tags = ['telemac2d','swmm']

    def _pre(self):
        """
        Defining the studies
        """

        # single scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_27manholes.cas')


        # single parallel mode
        #cas = TelemacCas('t2d_27manholes.cas', get_dico('telemac2d'))
        #cas.set('PARALLEL PROCESSORS', 4)

        #self.add_study('vnv_2',
         #              'telemac2d',
         #              't2d_27manholes.cas',
         #              cas=cas)

        #del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_multi.slf',
                            eps=[1e-6])

        # Comparison with the last time frame of the reference file.
        #self.check_epsilons('vnv_2:T2DRES',
        #                    'f2d_multi_par.slf',
        #                    eps=[1e-6])

        # Comparison between sequential and parallel run.
        #self.check_epsilons('vnv_1:T2DRES',
        #                    'vnv_2:T2DRES',
        #                    eps=[1e-6])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines
                # Getting files
        vnv_1_t2dgeo = self.get_study_file('vnv_1:T2DGEO')
        res_vnv_1_t2dgeo = TelemacFile(vnv_1_t2dgeo)
        bnd_file = self.get_study_file('vnv_1:T2DCLI')
        res_vnv_1_t2dgeo = TelemacFile(vnv_1_t2dgeo, bnd_file)
        
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        #TODO: Redo figures from documentation
        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   aspect_ratio='equal',
                   plot_mesh=True,
                   annotate_bnd=True,
                   fig_size=(12, 12),
                   fig_name='img/Mesh')
        # Plotting BOTTOM at 0
        vnv_plot2d('BOTTOM',
                   res_vnv_1_t2dres,
                   record=0,
                   cbar_label='Bottom elevation (m)',
                   filled_contours=True,
                   fig_size=(18, 12),
                   fig_name='img/bathy')

        # Plotting WATER DEPTH at -1
        vnv_plot2d('WATER DEPTH',
                   res_vnv_1_t2dres,
                   record=-1,
                   cbar_label='Free surface (m)',
                   filled_contours=True,
                   fig_size=(18, 12),
                   fig_name='img/waterDepth_tf')
                   
        # Plotting VELOCITY at 60
        vnv_plot2d('VELOCITY',
                   res_vnv_1_t2dres,
                   record=60,
                   cbar_label='Velocity (m/s)',
                   filled_contours=True,
                   vect_name='VELOCITY',
                   fig_size=(18, 12),
                   fig_name='img/Velocity_1h')
                   
        # Plotting VELOCITY at -1
        vnv_plot2d('VELOCITY',
                   res_vnv_1_t2dres,
                   record=-1,
                   cbar_label='Velocity (m/s)',
                   filled_contours=True,
                   fig_size=(18, 12),
                   fig_name='img/Velocity_tf')

        # Closing files
        res_vnv_1_t2dgeo.close()
        res_vnv_1_t2dres.close()
