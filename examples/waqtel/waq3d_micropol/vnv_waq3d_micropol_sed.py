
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

        # Sedimentation cas file

        cas = TelemacCas('t3d_waq3d_micropol_sed.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 5)
        self.add_study('vnv_sed',
                       'telemac3d',
                       't3d_waq3d_micropol_sed.cas',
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

        t3dres = self.get_study_file('vnv_sed:T3DRES')
        res = TelemacFile(t3dres)
        #Plotting mesh
        vnv_plot2d('ELEVATION Z',
                   res,
                   plot_mesh=True,
                   fig_size=(20, 5),
                   fig_name='img/sed/res_mesh')
        
                # Plotting VELOCITY U at -1
            

        vnv_plot2d('VELOCITY U',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$m/s$',
                   fig_size=(20, 5),
                   fig_name='img/sed/velocity_cut_f')
        vnv_plot2d(\
                   'BED SEDIMENTS',
                   res,
                   record=0,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   fig_name="img/sed/SF_i",
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='$g/l$',
                   filled_contours=True)

        vnv_plot2d(\
                   'BED SEDIMENTS',
                   res,
                   record=-1,
                   xlim=[0, 10],
                   fig_size=(20, 5),
                   fig_name="img/sed/SF_f",
                   x_label='$x$ (m)', y_label='$y$ (m)',
                   cbar_label='$g/l$',
                   filled_contours=True)

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=-1,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$g/l$',
                   fig_size=(20, 5),
                   fig_name='img/sed/SS_f')

        vnv_plot2d('SUSPENDED LOAD',
                   res,
                   poly=[[0., 0.], [10, 0.]],
                   record=0,
                   filled_contours=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='$g/l$',
                   fig_size=(20, 5),
                   fig_name='img/sed/SS_i')

        # Comparison of tracers (1D slice):

        # Getting array of time values from file
        times = res.times

        # List of points we want to display
        points = [[25., 0.,0],[25., 0.,0.5],[25., 0.,1.]]

        data1 = res.get_timeseries_on_points('SUSPENDED LOAD', points)
        data2 = res.get_timeseries_on_points('BED SEDIMENTS', points)
        fig, ax = plt.subplots(figsize=(10, 5))

        # for each plot adding a history plot with a label node_(law)
        plot1d(ax, times, data1[2, :],color='lime',
               x_label='$t$(s)',
               y_label='tracer concentration',
               plot_label='SPM ($SS$) (z=1m)')
        
        plot1d(ax, times, data1[1, :],color='green',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='SPM ($SS$)(z=0.5m)')

        plot1d(ax, times, data1[0, :],color='olive',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='SPM ($SS$)(z=0m)')

        plot1d(ax, times, data2[0, :],linewidth=2,color='red',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='Bed sediment ($SF$)(z=0m)')

        plot1d(ax, [250,250],[0,1],linestyle='dashed',
               color='blue',
               x_label='$t$ (s)',
               y_label='tracer concentration',
               plot_label='$h/w$')


        
        ax.legend()
        fig_name = 'img/sed/res_sed'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        
        """
        Tracer animation
        """
        for k in range(100):
            vnv_plot2d('SUSPENDED LOAD',
                       res,
                       poly=[[0., 0.], [10, 0.]],
                       record=k,
                       filled_contours=True,
                       vmin=-0.1,
                       vmax=1,
                       x_label='$x$ (m)', y_label='$z$ (m)',
                       cbar_label='$g/l$',
                       fig_size=(20, 5),
                       fig_name='img/sed/anim/SS'+str(k))
            
            vnv_plot2d('BED SEDIMENTS',
                       res,
                       xlim=[0, 10],
                       record=k,
                       filled_contours=True,
                       vmin=-0.1,
                       vmax=1,
                       x_label='$x$ (m)', y_label='$y$ (m)',
                       cbar_label='$g/l$',
                       fig_size=(20, 5),
                       fig_name='img/sed/anim/SF'+str(k))
            
