
"""
Validation script for bumpsub
"""
import numpy as np
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d', 'fv']

    def _pre(self):
        """
        Defining the studies
        """
        #======================================================================
        # REF run without bottom friction
        cas = TelemacCas('t2d_debug_bc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('TYPE OF BOUNDARY CONDITION FOR KINETIC SCHEME', 2)
        cas.set('LAW OF BOTTOM FRICTION', 0)
        self.add_study('ref_seq', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        #cas.set('PARALLEL PROCESSORS', 4)
        #self.add_study('kin1_par', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        del cas

        #======================================================================
        # KIN1 run
        cas = TelemacCas('t2d_debug_bc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('TYPE OF BOUNDARY CONDITION FOR KINETIC SCHEME', 2)
        self.add_study('kin1_seq', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        #cas.set('PARALLEL PROCESSORS', 4)
        #self.add_study('kin1_par', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        del cas

        #======================================================================
        # HLLC run
        cas = TelemacCas('t2d_debug_bc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 5)
        self.add_study('hllc_seq', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        #cas.set('PARALLEL PROCESSORS', 4)
        #self.add_study('hllc_par', 'telemac2d', 't2d_debug_bc.cas', cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
        import matplotlib.pylab as plt
        from postel.plot_vnv import vnv_plot3d, vnv_plot2d, vnv_plot1d, vnv_plotbar, \
                vnv_plot1d_polylines, vnv_plot1d_history, vnv_plotbar_cpu_times
        from postel.plot_vnv import plot2d_triangle_mesh, plot2d_scalar_filled_contour, \
                plot2d_vectors
        from os import path
        import numpy as np
        #======================================================================
        # GET TELEMAC RESULT FILES:
        #
        # Load all results as a list:
        res_list, res_labels = self.get_study_res(module='T2D', whitelist=['seq'])
        geom_res, _ = self.get_study_res('kin1_seq:T2DGEO', load_bnd=True)
        kin1_res, _ = self.get_study_res('kin1_seq:T2DRES')

        #======================================================================
        # PLOT GEOM
        vnv_plot2d(\
            '',
            geom_res,
            record=0,
            fig_size=(10, 5),
            fig_name="img/geometry_bnd",
            annotate_bnd=True,
            plot_mesh=True)

        vnv_plot2d(\
            '',
            geom_res,
            record=0,
            fig_size=(10, 5),
            fig_name="img/geometry_liq_bnd",
            annotate_liq_bnd=True,
            annotate_bnd=True,
            plot_mesh=True)

        #======================================================================
        # PLOT REF
        res, _ = self.get_study_res('ref_seq:T2DRES')
        record = -1

        UX = res.get_data_value('VELOCITY U', record)
        UY = res.get_data_value('VELOCITY V', record)
        U = np.sqrt(UX**2 + UY**2)
        fig, ax = plt.subplots(figsize=(12, 5))
        cbar_deco = {'shrink': 0.5,}

        plot2d_triangle_mesh(ax, res.tri)
        plot2d_scalar_filled_contour(fig, ax, res.tri, U, data_name='velocity',
                                     cbar_properties=cbar_deco, alpha=0.5)

        plot2d_vectors(fig, ax, res.tri, UX, UY, data_name='Velocity',\
                       normalize=False, scale=30,
                       color='k', width=0.002, headwidth=3., headlength=4.)

        ax.set_aspect('equal')
        plt.savefig("img/velocity_ref", dpi=300)
        plt.close(fig)

        #======================================================================
        # PLOT RES
        res = kin1_res
        records = [0, 1, 2, 3, 4, 5, 10, 20, 30, 60]
        #records = range(10)

        print(res.varnames)

        for idx, record in enumerate(records):

            H = res.get_data_value('WATER DEPTH', record)
            UX = res.get_data_value('VELOCITY U', record)
            UY = res.get_data_value('VELOCITY V', record)
            U = np.sqrt(UX**2 + UY**2)

            # PLOT VELOCITY
            # -------------
            fig, ax = plt.subplots(figsize=(12, 5))
            cbar_deco = {'shrink': 0.5,}

            plot2d_triangle_mesh(ax, res.tri)
            plot2d_scalar_filled_contour(fig, ax, res.tri, U, data_name='velocity',
                                         cbar_properties=cbar_deco, alpha=0.5)

            plot2d_vectors(fig, ax, res.tri, UX, UY, data_name='Velocity',\
                           normalize=False, scale=30,
                           color='k', width=0.002, headwidth=3., headlength=4.)

            ax.set_aspect('equal')
            plt.savefig("img/velocity_{}".format(record), dpi=300)
            plt.close(fig)

            # PLOT VELOCITY ENTRY 1
            # ---------------------
            index = 576 #575, 574
            #print(UX[index], UY[index], U[index])

            xlim = [8., 10.1]
            ylim = [2.9, 5.1]

            fig, ax = plt.subplots(figsize=(6, 5))
            cbar_deco = {'shrink': 0.5,}

            ax.plot(res.tri.x[index], res.tri.y[index], 'o', color='r')
            plot2d_triangle_mesh(ax, res.tri)
            plot2d_scalar_filled_contour(fig, ax, res.tri, U, data_name='velocity',
                                         cbar_properties=cbar_deco, alpha=0.5)

            plot2d_vectors(fig, ax, res.tri, UX, UY, data_name='Velocity',\
                           normalize=False, scale=8,
                           color='k', width=0.004, headwidth=5., headlength=6.)

            ax.set_xlim(xlim[0], xlim[1])
            ax.set_ylim(ylim[0], ylim[1])
            ax.set_aspect('equal')
            plt.savefig("img/velocity_zoom_{}".format(record), dpi=300)
            plt.close(fig)

            # PLOT DEPTH ENTRY 1
            # ------------------
            fig, ax = plt.subplots(figsize=(6, 5))
            cbar_deco = {'shrink': 0.5,}

            ax.plot(res.tri.x[index], res.tri.y[index], 'o', color='r')
            plot2d_triangle_mesh(ax, res.tri)
            plot2d_scalar_filled_contour(fig, ax, res.tri, H, data_name='depth',
                                         cbar_properties=cbar_deco, alpha=0.5)

            plot2d_vectors(fig, ax, res.tri, UX, UY, data_name='Velocity',\
                           normalize=False, scale=8,
                           color='k', width=0.004, headwidth=5., headlength=6.)

            ax.set_xlim(xlim[0], xlim[1])
            ax.set_ylim(ylim[0], ylim[1])
            ax.set_aspect('equal')
            plt.savefig("img/depth_zoom_{}".format(record), dpi=300)
            plt.close(fig)

        #======================================================================
        # Delete results
        for res in res_list:
            res.close()
        geom_res.close()
        kin1_res.close()
        res.close()
