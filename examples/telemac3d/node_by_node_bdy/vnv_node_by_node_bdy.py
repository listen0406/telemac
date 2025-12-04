
"""
Validation script for mersey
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
        self.rank = 3
        self.tags = ['telemac3d']

    def _pre(self):
        """
        Defining the studies
        """

        # scalar mode
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_node_by_node_bdy.cas')

        # parallel mode
        cas = TelemacCas('t3d_node_by_node_bdy.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_node_by_node_bdy_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DHYD',
                            'f2d_node_by_node_bdy.slf',
                            eps=[1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DHYD',
                            'f2d_node_by_node_bdy.slf',
                            eps=[1e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DHYD',
                            'vnv_2:T3DHYD',
                            eps=[1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_node_by_node_bdy.slf',
                            eps=[1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_node_by_node_bdy.slf',
                            eps=[2e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[2e-6])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        # Getting files
        res_vnv_1_t2dgeo, _ = self.get_study_res('vnv_1:T3DGEO')
        vnv_1_t2dres = self.get_study_file('vnv_1:T3DHYD')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   fig_size=(12, 2),
                   fig_name='img/Mesh')

        # Plotting VELOCITY at final time step
        vnv_plot2d('VELOCITY',
                   res_vnv_1_t2dres,
                   record=-1,
                   cbar_label='Velocity (m/s)',
                   filled_contours=True,
                   vmin=0.0,
                   vmax=2.0,
                   nv=5,
                   vectors=True,
                   vectors_scale=35,
                   fig_size=(15, 2),
                   fig_name='img/Velocity')

        # Plotting Tracer at final time step
        vnv_plot2d('TRACER 1',
                   res_vnv_1_t2dres,
                   record=-1,
                   cbar_label='Tracer',
                   filled_contours=True,
                   vmin=0.9,
                   vmax=1.3,
                   nv=5,
                   fig_size=(15, 2),
                   fig_name='img/Tracer')

        # Closing files
        res_vnv_1_t2dgeo.close()
        res_vnv_1_t2dres.close()
