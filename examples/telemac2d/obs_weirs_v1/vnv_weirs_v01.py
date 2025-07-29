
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

        # v01: standrad weirs cas
        self.add_study('vnv_v01s','telemac2d','t2d_obstacle-weirs_v01.cas')
        cas = TelemacCas('t2d_obstacle-weirs_v01.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v01p','telemac2d','t2d_obstacle-weirs_v01.cas',cas=cas)
        del cas
        self.add_study('vnv_v01s-opt2','telemac2d','t2d_obstacle-weirs_v01_opt2.cas')

        # v02: weirs with one virtual pond in the middle
        self.add_study('vnv_v02s','telemac2d','t2d_obstacle-weirs_v02.cas')
        cas = TelemacCas('t2d_obstacle-weirs_v02.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v02p','telemac2d','t2d_obstacle-weirs_v02.cas',cas=cas)
        del cas
        self.add_study('vnv_v02s-opt2','telemac2d','t2d_obstacle-weirs_v02_opt2.cas')

        # v03: weirs with one physical pond in the middle
        self.add_study('vnv_v03s','telemac2d','t2d_obstacle-weirs_v03.cas')
        cas = TelemacCas('t2d_obstacle-weirs_v03.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v03p','telemac2d','t2d_obstacle-weirs_v03.cas',cas=cas)
        del cas
        self.add_study('vnv_v03s-opt2','telemac2d','t2d_obstacle-weirs_v03_opt2.cas')

        # v04: weirs with two physical ponds in the middle, including a pond-to-pond connection
        self.add_study('vnv_v04s','telemac2d','t2d_obstacle-weirs_v04.cas')
        cas = TelemacCas('t2d_obstacle-weirs_v04.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v04p','telemac2d','t2d_obstacle-weirs_v04.cas',cas=cas)
        del cas
        self.add_study('vnv_v04s-opt2','telemac2d','t2d_obstacle-weirs_v04_opt2.cas')

        # v05: slopping weirs, one way, then the other and then again the other
        self.add_study('vnv_v05s','telemac2d','t2d_obstacle-weirs_v05.cas')
        cas = TelemacCas('t2d_obstacle-weirs_v05.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v05p','telemac2d','t2d_obstacle-weirs_v05.cas',cas=cas)
        del cas
        self.add_study('vnv_v05s-opt2','telemac2d','t2d_obstacle-weirs_v05_opt2.cas')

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
        self.check_epsilons('vnv_v01s:T2DRES', 'f2d_weirs_v01.slf', eps=[1e-15])
        self.check_epsilons('vnv_v01s-opt2:T2DRES', 'f2d_weirs_v01_opt2.slf', eps=[1e-15])
        self.check_epsilons('vnv_v02s:T2DRES', 'f2d_weirs_v02.slf', eps=[1e-15])
        self.check_epsilons('vnv_v02s-opt2:T2DRES', 'f2d_weirs_v02_opt2.slf', eps=[1e-15])
        self.check_epsilons('vnv_v03s:T2DRES', 'f2d_weirs_v03.slf', eps=[1e-8])
        self.check_epsilons('vnv_v03s-opt2:T2DRES', 'f2d_weirs_v03_opt2.slf', eps=[1e-8])
        self.check_epsilons('vnv_v04s:T2DRES', 'f2d_weirs_v04.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 9e-5, 1e-15])
        self.check_epsilons('vnv_v04s-opt2:T2DRES', 'f2d_weirs_v04_opt2.slf',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 4e-5, 1e-15])
        self.check_epsilons('vnv_v05s:T2DRES','f2d_weirs_v05.slf',eps=[1e-15])
        self.check_epsilons('vnv_v05s-opt2:T2DRES','f2d_weirs_v05_opt2.slf',eps=[1e-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_v01s:T2DRES', 'vnv_v01p:T2DRES', eps=[1e-15])
        self.check_epsilons('vnv_v02s:T2DRES', 'vnv_v02p:T2DRES', eps=[1e-8])
        self.check_epsilons('vnv_v03s:T2DRES', 'vnv_v03p:T2DRES', eps=[1e-8])
        self.check_epsilons('vnv_v04s:T2DRES', 'vnv_v04p:T2DRES',
                            eps=[1e-6, 1e-6, 1e-6, 1e-6, 6e-5, 1e-15])
        self.check_epsilons('vnv_v05s:T2DRES','vnv_v05p:T2DRES',eps=[1e-15])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines, plot2d_triangle_mesh
        from postel.deco_vnv import decoVNV
        import matplotlib.pyplot as plt
        from matplotlib.patches import Polygon
        import numpy as np

        # ~~> Extracted results and data files
        t2dres_vnv = []
        t2dgeo_vnv = []
        t2dgeo_vnv.append(TelemacFile(self.get_study_file('vnv_v01s:T2DGEO'),self.get_study_file('vnv_v01s:T2DCLI')))
        t2dres_vnv.append(TelemacFile(self.get_study_file('vnv_v01s:T2DRES')))
        t2dgeo_vnv.append(TelemacFile(self.get_study_file('vnv_v02s:T2DGEO'),self.get_study_file('vnv_v02s:T2DCLI')))
        t2dres_vnv.append(TelemacFile(self.get_study_file('vnv_v02s:T2DRES')))
        t2dgeo_vnv.append(TelemacFile(self.get_study_file('vnv_v03s:T2DGEO'),self.get_study_file('vnv_v03s:T2DCLI')))
        t2dres_vnv.append(TelemacFile(self.get_study_file('vnv_v03s:T2DRES')))
        t2dgeo_vnv.append(TelemacFile(self.get_study_file('vnv_v04s:T2DGEO'),self.get_study_file('vnv_v04s:T2DCLI')))
        t2dres_vnv.append(TelemacFile(self.get_study_file('vnv_v04s:T2DRES')))
        t2dgeo_vnv.append(TelemacFile(self.get_study_file('vnv_v05s:T2DGEO'),self.get_study_file('vnv_v05s:T2DCLI')))
        t2dres_vnv.append(TelemacFile(self.get_study_file('vnv_v05s:T2DRES')))

        # "POND 1" extracted from the i2s
        xpo1=[660, 1280, 1900, 1280, 660]
        ypo1=[1220, 600, 1220, 1840, 1220]
        pond1 = Polygon(list(zip(xpo1,ypo1)), closed=True, facecolor='darkviolet', alpha=0.5, edgecolor='darkviolet')
        # "POND 2" extracted from the i2s
        xpo2=[1280, 1900, 2520, 1900, 1280]
        ypo2=[1840, 1220, 1840, 2460, 1840]
        pond2 = Polygon(list(zip(xpo2,ypo2)), closed=True, facecolor='darkorange', alpha=0.5, edgecolor='darkorange')
        # "WEIR 1" extracted from the i2s
        xwe1=[660, 1280]
        ywe1=[1220, 600]
        # "WEIR 2" extracted from the i2s
        xwe2=[1280, 1900]
        ywe2=[1840, 1220]
        # "WEIR 3" extracted from the i2s
        xwe3=[1900, 2520]
        ywe3=[2460, 1840]

        # ~~> Define positions for overlapping axes - 6 time frames
        s = 0.5
        p = [[ 0.0, 0.0, s, 1.0 ], [ s/2., 0.0, s, 1.0 ], [ s, 0.0, s, 1.0 ],
             [ 3*s/2., 0.0, s, 1.0], [ 2.*s, 0.0, s, 1.0], [ 5*s/2., 0.0, s, 1.0]]

        # ~~> Plotting 6 frames: free surface for each results
        for j, res_vnv in enumerate(t2dres_vnv):
            mesh = t2dgeo_vnv[j].tri
            fig = plt.figure(figsize=(10, 5))
            axs = []
            for i, pos in enumerate(p):
                scalar = res_vnv.get_data_value('FREE SURFACE', i*20)
                ax = fig.add_axes(pos)
                ax.set_aspect('equal')
                ax.set_facecolor('none')
                ax.set_xticks([])
                ax.set_yticks([])
                ax.set_xticklabels([])
                ax.set_yticklabels([])
                ax.set_frame_on(False)
                if j in [ 1, 2, 4 ]:
                    ax.plot(xpo1,ypo1, 'o-', color='darkviolet')
                if j == 4:
                    ax.plot(xpo2,ypo2, 'o-', color='darkorange')
                contour = ax.tricontourf(mesh, scalar, levels=np.linspace(1., 3., 11), cmap='viridis')
                #ax.set_title("t="+str(i*20), fontsize=12)
                ax.text(0.3, 0.05, "t="+str(i*20*15)+" (s)", transform=ax.transAxes, ha='left', va='top', fontsize=12)
                axs.append(ax)
            cbar = fig.colorbar(contour, ax=axs, orientation='vertical', fraction=0.02, pad=0.04)
            cbar.set_label("Free Surface (m)", labelpad=10, fontsize=12)
            cbar.ax.yaxis.set_label_position('left')
            fig_name = "img/FreeSurfaceMaps_v0"+str(j+1)
            print(" "*8+"~> Plotting {}".format(fig_name))
            fig.savefig(fig_name, bbox_inches='tight')
            plt.close('all')

        # ~~> Plotting 6 frames: tracer 1 for each results
        for j, res_vnv in enumerate(t2dres_vnv):
            mesh = t2dgeo_vnv[j].tri
            fig = plt.figure(figsize=(10, 5))
            axs = []
            for i, pos in enumerate(p):
                scalar = res_vnv.get_data_value('TRACER 1', i*20)
                ax = fig.add_axes(pos)
                ax.set_aspect('equal')
                ax.set_facecolor('none')
                ax.set_xticks([])
                ax.set_yticks([])
                ax.set_xticklabels([])
                ax.set_yticklabels([])
                ax.set_frame_on(False)
                if j in [ 1, 2, 4 ]:
                    ax.plot(xpo1,ypo1, 'o-', color='darkviolet')
                if j == 4:
                    ax.plot(xpo2,ypo2, 'o-', color='darkorange')
                contour = ax.tricontourf(mesh, scalar, levels=np.linspace(50., 100.00001, 11), cmap='copper')
                #ax.set_title("t="+str(i*20), fontsize=12)
                ax.text(0.3, 0.05, "t="+str(i*20*15)+" (s)", transform=ax.transAxes, ha='left', va='top', fontsize=12)
                axs.append(ax)
            cbar = fig.colorbar(contour, ax=axs, orientation='vertical', fraction=0.02, pad=0.04)
            cbar.set_label("Concentration 1 (-)", labelpad=10, fontsize=12)
            cbar.ax.yaxis.set_label_position('left')
            fig_name = "img/Tracer1Maps_v0"+str(j+1)
            print(" "*8+"~> Plotting {}".format(fig_name))
            fig.savefig(fig_name, bbox_inches='tight')
            plt.close('all')

        # ~~> Plotting mesh together with obstacles
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        fig, ax = plt.subplots(1, 1, figsize=(5.5, 5))

        plot2d_triangle_mesh(ax, mesh, color='k', linewidth=0.2, alpha=1.)

        ax.set_aspect('equal')
        ax.set_title('Domain mesh and its obstacles')

        ax.add_patch(pond1)
        plt.plot(xpo1,ypo1, 'o-', color='darkviolet', label = 'POND 1')
        ax.add_patch(pond2)
        plt.plot(xpo2,ypo2,'o-', color='darkorange', label = 'POND 2')
        plt.plot(xwe1,ywe1,'o-', color='limegreen', linewidth=2.0, label = 'WEIR 1')
        plt.plot(xwe2,ywe2,'o-', color='aquamarine', linewidth=2.0, label = 'WEIR 2')
        plt.plot(xwe3,ywe3,'o-', color='seagreen', linewidth=2.0, label = 'WEIR 3')
        plt.legend(bbox_to_anchor=(0.2, 0.7), loc='center', borderaxespad=0.)
        fig_name = "img/Obstacle"
        print(" "*8+"~> Plotting {}".format(fig_name))
        fig.savefig(fig_name)
        plt.close('all')

        # ~~>  Plotting free surface profiles along polyline for time frames [0, 20, 40, 60, 80, 100]
        for j, res_vnv in enumerate(t2dres_vnv):
            vnv_plot1d_polylines(\
                'FREE SURFACE',
                res_vnv, 'Elevation',
                fig_size=(10, 4),
                ylim=[1.,3.],
                poly=[[0, 0], [3000., 3000.0]],
                record=[0, 20, 40, 60, 80, 100],
                fig_name="img/FreeSurfaceProfs_v0"+str(j+1))

        # ~~>  Plotting tracer 1 profiles along polyline for time frames [0, 20, 40, 60, 80, 100]
        for j, res_vnv in enumerate(t2dres_vnv):
            vnv_plot1d_polylines(\
                'TRACER 1',
                res_vnv, 'Tracer 1',
                y_label='Concentration 1 (-)',
                fig_size=(10, 3),
                ylim=[50.,100.],
                poly=[[0, 0], [3000., 3000.0]],
                record=[0, 20, 40, 60, 80, 100],
                fig_name="img/Tracer1Profs_v0"+str(j+1))

        # ~~>  Plotting velocity vectors at the end of the simulation
        vnv_plot2d(\
            'VELOCITY',
            t2dres_vnv[3],
            record=-1,
            aspect_ratio='equal',
            cbar_label='Velocity (m/s)',
            filled_contours=True,
            vectors=True,
            vectors_scale=10,
            fig_size=(5.5, 5),
            fig_name="img/VelocityVect_v04",
            annotate_time=True)

        # Closing files
        for r in t2dgeo_vnv: r.close()
        for r in t2dres_vnv: r.close()
