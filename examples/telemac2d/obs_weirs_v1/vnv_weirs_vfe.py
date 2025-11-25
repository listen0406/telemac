"""
Validation script for obs_weirs_v1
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
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # v04: Method of characteristics
        # Scheme 1 for velocities also called the METHOD OF CHARACTERISTICS
        self.add_study('vnv_v04-char','telemac2d','t2d_obstacle-weirs_v04.cas')

        # v04: Finite element schemes
        # Scheme 14 for velocities also called the NERD scheme
        self.add_study('vnv_v04-nerd','telemac2d','t2d_obstacle-weirs_v04-nerd.cas')
        # Scheme 15 for velocities also called ERIA scheme
        self.add_study('vnv_v04-eria','telemac2d','t2d_obstacle-weirs_v04-eria.cas')
        # Scheme 5 (with scheme option 4) for velocities also called LIPS scheme
        self.add_study('vnv_v04-lips','telemac2d','t2d_obstacle-weirs_v04-lips.cas')

        # v04: Finite volume schemes
        # Scheme 1 (kin1) for finite volumes (so-called kinetic scheme order 1)
        self.add_study('vnv_v04-kin1','telemac2d','t2d_obstacle-weirs_v04-kin1.cas')
        # Scheme 1 (kin2) for finite volumes (so-called kinetic scheme order 2)
        self.add_study('vnv_v04-kin2','telemac2d','t2d_obstacle-weirs_v04-kin2.cas')
        # Scheme 5 (hllc) for finite volumes (so-called HLLC scheme)
        self.add_study('vnv_v04-hllc','telemac2d','t2d_obstacle-weirs_v04-hllc.cas')


        """
    def _run_case(self, name, study):
        Running a case

        @param name (str) name of the vnv study
        @param study (study) study to run
        """


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison of the sequential test with the last time frame of the reference file.
        self.check_epsilons('vnv_v04-nerd:T2DRES', 'f2d_weirs_v04-nerd.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 6e-5, 1e-15])
        self.check_epsilons('vnv_v04-eria:T2DRES', 'f2d_weirs_v04-eria.slf',
                            eps=[1e-8, 1e-6, 1e-6, 1e-6, 1e-15, 1e-15])
        self.check_epsilons('vnv_v04-lips:T2DRES', 'f2d_weirs_v04-lips.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 3e-4, 1e-15])
        self.check_epsilons('vnv_v04-kin1:T2DRES', 'f2d_weirs_v04-kin1.slf', eps=[1e-15])
        self.check_epsilons('vnv_v04-kin2:T2DRES', 'f2d_weirs_v04-kin2.slf', eps=[1e-15])
        self.check_epsilons('vnv_v04-hllc:T2DRES', 'f2d_weirs_v04-hllc.slf', eps=[1e-15])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        import matplotlib.pyplot as plt
        import numpy as np

        # ~~> Extracted results and data files
        res_vnv_v04_t2dgeo = TelemacFile(self.get_study_file('vnv_v04-char:T2DGEO'),self.get_study_file('vnv_v04-char:T2DCLI'))
        mesh = res_vnv_v04_t2dgeo.tri
        schemes = [ 'char', 'nerd', 'eria', 'lips', 'kin1', 'kin2', 'hllc' ]
        t2dres_vnv = []
        for s in schemes:
            t2dres_vnv.append(( s,TelemacFile(self.get_study_file('vnv_v04-'+s+':T2DRES')) ))

        # ~~> Define positions for overlapping axes - 6 time frames
        s = 0.5
        p = [[ 0.0, 0.0, s, 1.0 ], [ s/2., 0.0, s, 1.0 ], [ s, 0.0, s, 1.0 ],
             [ 3*s/2., 0.0, s, 1.0], [ 2.*s, 0.0, s, 1.0], [ 5*s/2., 0.0, s, 1.0]]

        # ~~> Plotting 6 frames: tracer 1 for each results
        for j, res_vnv in enumerate(t2dres_vnv):
            fig = plt.figure(figsize=(10, 5))
            axs = []
            for i, pos in enumerate(p):
                scalar = res_vnv[1].get_data_value('TRACER 1', i*20)
                ax = fig.add_axes(pos)
                ax.set_aspect('equal')
                ax.set_facecolor('none')
                ax.set_xticks([])
                ax.set_yticks([])
                ax.set_xticklabels([])
                ax.set_yticklabels([])
                ax.set_frame_on(False)
                contour = ax.tricontourf(mesh, scalar, levels=np.linspace(50., 100.00001, 11), cmap='copper')
                #ax.set_title("t="+str(i*20), fontsize=12)
                ax.text(0.3, 0.05, "t="+str(i*20*15)+" (s)", transform=ax.transAxes, ha='left', va='top', fontsize=12)
                axs.append(ax)
            cbar = fig.colorbar(contour, ax=axs, orientation='vertical', fraction=0.02, pad=0.04)
            cbar.set_label("Concentration 1 (-)", labelpad=10, fontsize=12)
            cbar.ax.yaxis.set_label_position('left')
            fig_name = "img/Tracer1Maps_v04-"+res_vnv[0]
            print(" "*8+"~> Plotting {}".format(fig_name))
            fig.savefig(fig_name, bbox_inches='tight')
            plt.close('all')

        # ~~> Plotting  velocity vectors at the end of the simulations
        for j, res_vnv in enumerate(t2dres_vnv):
        # ~~>  Plotting velocity vectors at the end of the simulation
            vnv_plot2d('VELOCITY', res_vnv[1],record=-1, aspect_ratio='equal',
                cbar_label='Velocity (m/s)', filled_contours=True, vectors=True,
                vectors_scale=10, fig_size=(5.5, 5), fig_name="img/VelocityVect_v04-"+res_vnv[0],
                annotate_time=True)


        #----------------------------------------------------------------------
        # Closing files
        res_vnv_v04_t2dgeo.close()
        for s,r in t2dres_vnv: r.close()
