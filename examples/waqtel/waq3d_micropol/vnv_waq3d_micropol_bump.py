
"""
Validation script for erosion in waqtel 3D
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
        self.rank = 2
        self.tags = ['telemac3d', 'waqtel']

    def _pre(self):
        """
        Defining the studies
        """

        # Domain initialisation with constant speed

        cas = TelemacCas('t3d_waq3d_micropol_init.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 5)
        self.add_study('vnv_init',
                       'telemac3d',
                       't3d_waq3d_micropol_init.cas',
                       cas=cas)

        # Erosion of bump of sediment
        cas = TelemacCas('t3d_waq3d_micropol_bump.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 5)

        self.add_study('vnv_bump',
                       'telemac3d',
                       't3d_waq3d_micropol_bump.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_history
        import matplotlib.pyplot as plt
        from postel.plot1d import plot1d
        from postel.plot2d import plot2d_triangle_mesh, plot2d_scalar_filled_contour
        import numpy as np

        t3dres = self.get_study_file('vnv_bump:T3DRES')
        res = TelemacFile(t3dres)

        #Plotting mesh
        vnv_plot2d('ELEVATION Z',
                   res,
                   plot_mesh=True,
                   fig_size=(20, 5),
                   fig_name='img/bump/res_mesh')
        
                # Plotting VELOCITY U at -1
            

        vnv_plot2d('VELOCITY U',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$m/s$',
                   fig_size=(20, 5),
                   fig_name='img/bump/velocity_cut_f')
        vnv_plot2d(\
                   'BED SEDIMENTS',
                   res,
                   record=0,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='$kg/m^2$',
                   fig_name="img/bump/SF_i",
                   filled_contours=True)

        vnv_plot2d(\
                   'BED SEDIMENTS',
                   res,
                   record=-1,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='$kg/m^2$',
                   fig_name="img/bump/SF_f",
                   filled_contours=True)

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$g/l$',
                   fig_size=(20, 5),
                   fig_name='img/bump/SS_f')

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=75,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$g/l$',
                   fig_size=(20, 5),
                   fig_name='img/bump/SS_mid')


        
        """
        Tracer animation
        """
        # for k in range(150):
        #     vnv_plot2d('SUSPENDED LOAD',
        #                res,
        #                poly=[[0., 0.], [10, 0.]],
        #                record=k,
        #                filled_contours=True,
        #                vmin=-0.1,
        #                vmax=210,
        #                x_label='$x$ (m)', y_label='$z$ (m)',
        #                cbar_label='$g/l$',
        #                fig_size=(20, 5),
        #                fig_name='img/bump/anim/SS'+str(k))
            
        #     vnv_plot2d('BED SEDIMENTS',
        #                res,
        #                xlim=[0, 10],
        #                record=k,
        #                filled_contours=True,
        #                vmin=-0.1,
        #                vmax=20,
        #                x_label='$x$ (m)', y_label='$y$ (m)',
        #                cbar_label='$kg/m^2$',
        #                fig_size=(20, 5),
        #                fig_name='img/bump/anim/SF'+str(k))
            
