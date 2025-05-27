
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
        self.rank = 4
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_node_by_node_bdy.cas')

        # parallel mode
        cas = TelemacCas('t2d_node_by_node_bdy.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_node_by_node_bdy_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_node_by_node_bdy.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_node_by_node_bdy.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 1e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 1e-6])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_history
        # Getting files
        res_vnv_1_t2dgeo, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   annotate_bnd=True,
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
