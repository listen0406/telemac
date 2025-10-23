
"""
Validation script for obs_closures, based on the mersey test case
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
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # mersey scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_obstacle-mersey.cas')


        # mersey parallel mode
        cas = TelemacCas('t2d_obstacle-mersey.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_obstacle-mersey.cas',
                       cas=cas)

        del cas


    def _check_results(self):
        """
        Post-treatment comparisons
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_obs-mersey.slf',
                            eps=[0.029, 0.13, 0.020, 0.020, 1e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_obs-mersey.slf',
                            eps=[0.080, 0.30, 0.040, 0.040, 1e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[0.072, 0.38, 0.032, 0.032, 1e-8])


    def _post(self):
        """
        Post-treatment plotting
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_history
        from postel.deco_vnv import decoVNV
        import matplotlib.pyplot as plt
        from postel.plot2d import plot2d_scalar_filled_contour

        res_vnv_1_t2dgeo, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t2dgeo,
                   plot_mesh=True,
                   annotate_bnd=True,
                   fig_name='img/Mesh')


        # Plotting BOTTOM at 0
        vnv_plot2d('BOTTOM',
                   res_vnv_1_t2dres,
                   record=0,
                   cbar_label='Bottom elevation (m)',
                   filled_contours=True,
                   fig_size=(8, 5),
                   fig_name='img/Bathy')

        #Plotting bathymetry together with barrages

        # "BARRAGE 2" extracted from the i2s
        xpo2=[347576.399096, 347567.294310, 347603.713452, 347712.970879, 347804.018734, 347904.171375, 348058.952729]
        ypo2=[381283.921008, 380610.166879, 380063.879747, 379563.116543, 379089.667696, 378579.799706, 377960.674290]
        # "BARRAGE 1" extracted from the i2s
        xpo1=[339971.209047, 340737.698554, 341657.485962, 342960.518124, 343956.954484]
        ypo1=[377646.253084, 378374.418116, 378527.716017, 377876.199936, 376803.114627]

        # ~~> hardcoded method with polygons
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        fig, ax = plt.subplots(1, 1, figsize=(8, 5))

        mesh = res_vnv_1_t2dres.tri
        scalar = res_vnv_1_t2dres.get_data_value('BOTTOM', 0)

        plot2d_scalar_filled_contour(
            fig, ax, mesh, scalar, data_name='(m)',
            vmin=-20,vmax=12, nv=9,
            cbar_ticks=(-20.,-16.,-12.,-8.,-4.,0.,4.,8.,12.), extend='neither',
            #cbar_properties={'shrink':0.5},
            cmap_name='viridis', colorbar=True)

        ax.set_aspect('equal')
        ax.set_title('Bottom elevation (m)')

        plt.plot(xpo1,ypo1, 'o-', color='green', label = 'BARRAGE 1')
        plt.plot(xpo2,ypo2, 'o-', color='blue', label = 'BARRAGE 2')
        plt.legend(bbox_to_anchor=(0.8, 0.7), loc='center', borderaxespad=0.)
        fig_name = "img/Obstacles"
        print(" "*8+"~> Plotting {}".format(fig_name))
        fig.savefig(fig_name)
        plt.close('all')

        # Plotting at points
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_1_t2dres,
                '',
                points_labels=['sea tide','inside closure','upstream porous'],
                points=[[316674,400566],[341439,377694],[348803,380109]],
                fig_size=(7, 5),
                fig_name='img/TimeSeries',
#                fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 89100.],
                ylim=[0, 10]
        )

        # Plotting VELOCITY at t = 11200 s
        vnv_plot2d('VELOCITY',
                   res_vnv_1_t2dres,
                   time=11200,
                   cbar_label='Velocity (m/s)',
                   plot_mesh=True,
                   cbar_priority='vector',
                   colored_vectors=True,
                   grid_resolution=[50, 50],
                   fig_size=(8, 5),
                   fig_name='img/VelocityEbb')

        # Plotting VELOCITY at t = 40000 s
        vnv_plot2d('VELOCITY',
                   res_vnv_1_t2dres,
                   time=40000,
                   cbar_label='Velocity (m/s)',
                   plot_mesh=True,
                   cbar_priority='vector',
                   colored_vectors=True,
                   grid_resolution=[50, 50],
                   fig_size=(8, 5),
                   fig_name='img/VelocityFlood')

        # Closing files
        res_vnv_1_t2dgeo.close()
        res_vnv_1_t2dres.close()
