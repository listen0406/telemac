
"""
Validation script for obs_siphon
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

        # v01: standrad siphon cas
        self.add_study('vnv_v01s','telemac2d','t2d_siphon_v01.cas')
        cas = TelemacCas('t2d_siphon_v01.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v01p','telemac2d','t2d_siphon_v01.cas',cas=cas)
        del cas
        self.add_study('vnv_v01s-opt2','telemac2d','t2d_siphon_v01_opt2.cas')

        # v02: siphon with a virtual pond, with half the domain mesh
        self.add_study('vnv_v02s','telemac2d','t2d_siphon_v02.cas')
        cas = TelemacCas('t2d_siphon_v02.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v02p','telemac2d','t2d_siphon_v02.cas',cas=cas)
        del cas
        self.add_study('vnv_v02s-opt2','telemac2d','t2d_siphon_v02_opt2.cas')

        # v03: siphon with a real pond
        self.add_study('vnv_v03s','telemac2d','t2d_siphon_v03d.cas')
        cas = TelemacCas('t2d_siphon_v03d.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v03p','telemac2d','t2d_siphon_v03d.cas',cas=cas)
        del cas
        self.add_study('vnv_v03s-opt2','telemac2d','t2d_siphon_v03d_opt2.cas')
        self.add_study('vnv_va3s','telemac2d','t2d_siphon_v03a.cas')
        self.add_study('vnv_va3s-opt2','telemac2d','t2d_siphon_v03a_opt2.cas')
        self.add_study('vnv_vb3s','telemac2d','t2d_siphon_v03b.cas')
        self.add_study('vnv_vb3s-opt2','telemac2d','t2d_siphon_v03b_opt2.cas')
        self.add_study('vnv_vc3s','telemac2d','t2d_siphon_v03c.cas')
        self.add_study('vnv_vc3s-opt2','telemac2d','t2d_siphon_v03c_opt2.cas')

        # v04: siphon between two real ponds
        self.add_study('vnv_v04s','telemac2d','t2d_siphon_v04.cas')
        cas = TelemacCas('t2d_siphon_v04.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_v04p','telemac2d','t2d_siphon_v04.cas',cas=cas)
        del cas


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
        self.check_epsilons('vnv_v01s:T2DRES', 'f2d_siphon_v01.slf', eps=[1e-5])
        self.check_epsilons('vnv_v01s-opt2:T2DRES', 'f2d_siphon_v01_opt2.slf', eps=[1e-5])
        self.check_epsilons('vnv_v02s:T2DRES', 'f2d_siphon_v02.slf', eps=[1e-11])
        self.check_epsilons('vnv_v02s-opt2:T2DRES', 'f2d_siphon_v02_opt2.slf', eps=[1e-11])
        self.check_epsilons('vnv_v03s:T2DRES', 'f2d_siphon_v03d.slf', eps=[1e-11])
        self.check_epsilons('vnv_v03s-opt2:T2DRES', 'f2d_siphon_v03d_opt2.slf', eps=[1e-11])
        self.check_epsilons('vnv_va3s:T2DRES', 'f2d_siphon_v03a.slf',
                            eps=[9e-4, 9e-4, 0.019, 0.20, 1e-15])
        self.check_epsilons('vnv_va3s-opt2:T2DRES', 'f2d_siphon_v03a_opt2.slf',
                            eps=[9e-4, 9e-4, 0.019, 0.20, 1e-15])
        self.check_epsilons('vnv_vb3s:T2DRES', 'f2d_siphon_v03b.slf', eps=[1e-10])
        self.check_epsilons('vnv_vb3s-opt2:T2DRES', 'f2d_siphon_v03b_opt2.slf', eps=[1e-10])
        self.check_epsilons('vnv_vc3s:T2DRES', 'f2d_siphon_v03c.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])
        self.check_epsilons('vnv_vc3s-opt2:T2DRES', 'f2d_siphon_v03c_opt2.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])
        self.check_epsilons('vnv_v04s:T2DRES', 'f2d_siphon_v04.slf', eps=[1e-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_v01s:T2DRES', 'vnv_v01p:T2DRES', eps=[1e-5])
        self.check_epsilons('vnv_v02s:T2DRES', 'vnv_v02p:T2DRES', eps=[1e-11])
        self.check_epsilons('vnv_v03s:T2DRES', 'vnv_v03p:T2DRES', eps=[1e-11])
        self.check_epsilons('vnv_v04s:T2DRES', 'vnv_v04p:T2DRES', eps=[1e-15])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_history
        from postel.deco_vnv import decoVNV
        import matplotlib.pyplot as plt
        from postel.plot2d import plot2d_scalar_filled_contour

        res_vnv_v01s_t2dgeo = TelemacFile(self.get_study_file('vnv_v01s:T2DGEO'),self.get_study_file('vnv_v01s:T2DCLI'))
        res_vnv_v01s_t2dres = TelemacFile(self.get_study_file('vnv_v01s:T2DRES'))
        res_vnv_v02s_t2dres = TelemacFile(self.get_study_file('vnv_v02s:T2DRES'))
        res_vnv_va3s_t2dres = TelemacFile(self.get_study_file('vnv_va3s:T2DRES'))
        res_vnv_vb3s_t2dres = TelemacFile(self.get_study_file('vnv_vb3s:T2DRES'))
        res_vnv_vc3s_t2dres = TelemacFile(self.get_study_file('vnv_vc3s:T2DRES'))
        res_vnv_vd3s_t2dres = TelemacFile(self.get_study_file('vnv_v03s:T2DRES'))
        res_vnv_v04s_t2dres = TelemacFile(self.get_study_file('vnv_v04s:T2DRES'))

        # "POND 1" extracted from the i2s
        xpo1=[0, 220, 220, 0, 0]
        ypo1=[220, 220, 0, 0, 220]
        # "POND 2" extracted from the i2s
        xpo2=[300, 520, 520, 300, 300]
        ypo2=[220, 220, 0, 0, 220]
        # "SIPHON 1" extracted from the i2s
        xpo3=[100, 410]
        ypo3=[90, 100]

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_v01s_t2dgeo,
                   aspect_ratio='equal',
                   plot_mesh=True,
                   annotate_bnd=True,
                   xlim=[-10,530],ylim=[-10,230],
                   fig_size=(10, 4),
                   fig_name='img/Mesh')

        #Plotting starting depth of both reservoirs with obstacles
        # ~~> hardcoded method with polygons
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        fig, ax = plt.subplots(1, 1, figsize=(10, 4))

        mesh = res_vnv_v01s_t2dres.tri
        scalar = res_vnv_v01s_t2dres.get_data_value('FREE SURFACE', 0)

        plot2d_scalar_filled_contour(
            fig, ax, mesh, scalar, data_name='(m)',
            vmin=1.5,vmax=4.5, nv=12,
            cbar_ticks=(2.,3.,4.), extend='neither',
            #cbar_properties={'shrink':0.5},
            cmap_name='viridis', colorbar=True)

        ax.set_aspect('equal')
        ax.set_xlim(-10, 530)
        ax.set_ylim(-10, 230)
        ax.set_title('Starting Water Depth (m)')

        plt.plot(xpo1,ypo1, 'o-', color='darkviolet', label = 'POND 1')
        plt.plot(xpo2,ypo2,'o-', color='darkorange', label = 'POND 2')
        plt.plot(xpo3,ypo3,'o-', color='tomato', label = 'SIPHON 1')
        plt.legend(bbox_to_anchor=(0.2, 0.7), loc='center', borderaxespad=0.)
        fig_name = "img/Obstacle"
        print(" "*8+"~> Plotting {}".format(fig_name))
        fig.savefig(fig_name)
        plt.close('all')

        #Plotting starting depth of only one reservoir with obstacles
        # ~~> hardcoded method with polygons
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        fig, ax = plt.subplots(1, 1, figsize=(10, 4))

        mesh = res_vnv_v02s_t2dres.tri
        scalar = res_vnv_v02s_t2dres.get_data_value('FREE SURFACE', 0)

        plot2d_scalar_filled_contour(
            fig, ax, mesh, scalar, data_name='(m)',
            vmin=1.5,vmax=4.5, nv=12,
            cbar_ticks=(2.,3.,4.), extend='neither',
            #cbar_properties={'shrink':0.5},
            cmap_name='viridis', colorbar=True)

        ax.set_aspect('equal')
        ax.set_xlim(-10, 530)
        ax.set_ylim(-10, 230)
        ax.set_title('Starting Water Depth (m)')

        plt.plot(xpo1,ypo1, 'o-', color='darkviolet', label = 'POND 1')
        plt.plot(xpo3,ypo3,'o-', color='tomato', label = 'SIPHON 1')
        plt.legend(bbox_to_anchor=(0.2, 0.7), loc='center', borderaxespad=0.)
        fig_name = "img/HalfReservoirDepth"
        print(" "*8+"~> Plotting {}".format(fig_name))
        fig.savefig(fig_name)
        plt.close('all')

        #Plotting starting depth of only one reservoir with obstacles
        # ~~> hardcoded method with polygons
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        fig, ax = plt.subplots(1, 1, figsize=(10, 4))

        mesh = res_vnv_v01s_t2dres.tri
        scalar = res_vnv_v01s_t2dres.get_data_value('FREE SURFACE', 0)

        plot2d_scalar_filled_contour(
            fig, ax, mesh, scalar, data_name='(m)',
            vmin=1.5,vmax=4.5, nv=12,
            cbar_ticks=(2.,3.,4.), extend='neither',
            #cbar_properties={'shrink':0.5},
            cmap_name='viridis', colorbar=True)

        ax.set_aspect('equal')
        ax.set_xlim(-10, 530)
        ax.set_ylim(-10, 230)
        ax.set_title('Starting Water Depth (m)')

        plt.plot(xpo1,ypo1, 'o-', color='darkviolet', label = 'POND 1')
        plt.plot(xpo3,ypo3,'o-', color='tomato', label = 'SIPHON 1')
        plt.legend(bbox_to_anchor=(0.2, 0.7), loc='center', borderaxespad=0.)
        fig_name = "img/BothReservoirDepth"
        print(" "*8+"~> Plotting {}".format(fig_name))
        fig.savefig(fig_name)
        plt.close('all')

        #Plotting time series v01
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_v01s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_v01',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )

        #Plotting time series
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_v01s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/CloseTimeseries_v01',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[3600., 6000],
                ylim=[2.9, 3.1]
        )
        #Plotting time series va3
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_va3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_va3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )

        #Plotting time series
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_va3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/CloseTimeseries_va3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[3600., 6000],
                ylim=[2.9, 3.1]
        )
        #Plotting time series v04
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_v04s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_v04',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )

        #Plotting time series
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_v04s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/CloseTimeseries_v04',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[3600., 6000],
                ylim=[2.9, 3.1]
        )
        #Plotting time series v03a,b,c,d
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_va3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_va3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )
        #Plotting time series v03a,b,c,d
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_vb3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_vb3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )
        #Plotting time series v03a,b,c,d
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_vc3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_vc3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )
        #Plotting time series v03a,b,c,d
        vnv_plot1d_history(\
                'FREE SURFACE',
                res_vnv_vd3s_t2dres,
                '',
                points_labels=['at the sink (left)','at the source (right)', 'elsewhere on the left', 'elsewhere on the right'],
                points=[[100,90],[410,100],[100,150],[410,150]],
                fig_size=(10, 4),
                fig_name='img/WholeTimeseries_vd3',
                #fig_title='FREE SURFACE',
                x_label='t (s) ',
                y_label='Free surface (m)',
                xlim=[0., 6000],
                ylim=[1.5, 4.5]
        )

        # Closing files
        res_vnv_v01s_t2dgeo.close()
        res_vnv_v01s_t2dres.close()
        res_vnv_v02s_t2dres.close()
        res_vnv_va3s_t2dres.close()
        res_vnv_vb3s_t2dres.close()
        res_vnv_vc3s_t2dres.close()
        res_vnv_vd3s_t2dres.close()
        res_vnv_v04s_t2dres.close()
