"""
Validation script for rouse-t3d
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
        self.tags = ['telemac3d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # rouse-t3d scalar mode T3D+GAI
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_rouse-t3d.cas')

        # rouse-t3d parallel mode T3D+GAI
        cas = TelemacCas('t3d_rouse-t3d.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 2)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_rouse-t3d_par.cas',
                       cas=cas)

        del cas

        # rouse-t3d with tanh mesh stretching
        self.add_study('vnv_3',
                       'telemac3d',
                       't3d_rouseTanh-t3d.cas')

        # rouse-t3d parallel mode T3D+GAI
        cas = TelemacCas('t3d_rouseTanh-t3d.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 2)

        self.add_study('vnv_4',
                       'telemac3d',
                       't3d_rouseTanh-t3d_par.cas',
                       cas=cas)

        del cas

        # rouse-t3d scalar mode T3D+GAI
        self.add_study('vnv_5',
                       'telemac3d',
                       't3d_rouse-t3d_schdta2.cas')

        # rouse-t3d parallel mode T3D+GAI
        cas = TelemacCas('t3d_rouse-t3d_schdta2.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 2)

        self.add_study('vnv_6',
                       'telemac3d',
                       't3d_rouse-t3d_schdta2_par.cas',
                       cas=cas)

        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:GAIRES',
                            'gai_ref_rouse-t3d.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:GAIRES',
                            'gai_ref_rouse-t3d.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_rouse-t3d.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_rouse-t3d.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:GAIRES',
                            'gai_ref_rouseTanh-t3d.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:GAIRES',
                            'gai_ref_rouseTanh-t3d.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:GAIRES',
                            'vnv_4:GAIRES',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T3DRES',
                            'f3d_rouseTanh-t3d.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T3DRES',
                            'f3d_rouseTanh-t3d.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T3DRES',
                            'vnv_4:T3DRES',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:GAIRES',
                            'gai_ref_rouse-t3d_schdta2.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:GAIRES',
                            'gai_ref_rouse-t3d_schdta2.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:GAIRES',
                            'vnv_6:GAIRES',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T3DRES',
                            'f3d_rouse-t3d_schdta2.slf',
                            eps=[1.e-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:T3DRES',
                            'f3d_rouse-t3d_schdta2.slf',
                            eps=[1.e-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:T3DRES',
                            'vnv_6:T3DRES',
                            eps=[1.e-11])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        from postel.plot1d import plot1d
        import matplotlib.pyplot as plt
        # Getting files
        vnv_1_t3dres = self.get_study_file('vnv_1:T3DRES')
        res_vnv_1_t3dres = TelemacFile(vnv_1_t3dres)
        vnv_1_t3dhyd = self.get_study_file('vnv_1:T3DHYD')
        res_vnv_1_t3dhyd = TelemacFile(vnv_1_t3dhyd)
        # for tanh prof
        vnv_3_t3dhyd = self.get_study_file('vnv_3:T3DHYD')
        res_vnv_3_t3dhyd = TelemacFile(vnv_3_t3dhyd)
        vnv_3_t3dres = self.get_study_file('vnv_3:T3DRES')
        res_vnv_3_t3dres = TelemacFile(vnv_3_t3dres)
        # for schdta = 2
        vnv_5_t3dhyd = self.get_study_file('vnv_5:T3DHYD')
        res_vnv_5_t3dhyd = TelemacFile(vnv_5_t3dhyd)
        vnv_5_t3dres = self.get_study_file('vnv_5:T3DRES')
        res_vnv_5_t3dres = TelemacFile(vnv_5_t3dres)

        points = [2000., 0.]
        points2 = [[2000.,0.]]

        timeseries_z = res_vnv_1_t3dres.get_timeseries_on_vertical_segment(\
                'ELEVATION Z', points)
        timeseries_z2 = res_vnv_3_t3dres.get_timeseries_on_vertical_segment(\
                'ELEVATION Z', points)
        timeseries_z3 = res_vnv_5_t3dres.get_timeseries_on_vertical_segment(\
                'ELEVATION Z', points)
        timeseries_vel = res_vnv_1_t3dres.get_timeseries_on_vertical_segment(\
                'VELOCITY U', points)

        fig, ax = plt.subplots(figsize=(12, 7))

        # Plotting vertical section
        plot1d(ax, timeseries_vel[:,-1], timeseries_z[:,-1],
               x_label='Velocity U [m/s]',
               y_label='Elevation Z [m]',
               plot_label=\
         'Velocity profile on the vertical at {} at the last time step'\
         .format(points))

        ax.legend()

        fig_name = 'img/velocityU_profile'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        timeseries_conc = res_vnv_1_t3dres.get_timeseries_on_vertical_segment(\
                'COH SEDIMENT1', points)
        timeseries_conc2 = res_vnv_3_t3dres.get_timeseries_on_vertical_segment(\
                'COH SEDIMENT1', points)
        timeseries_conc3 = res_vnv_5_t3dres.get_timeseries_on_vertical_segment(\
                'COH SEDIMENT1', points)

        ustar = res_vnv_1_t3dhyd.get_timeseries_on_points('FRICTION VELOCIT', points2)
        ustar2 = res_vnv_3_t3dhyd.get_timeseries_on_points('FRICTION VELOCIT', points2)
        ustar3 = res_vnv_5_t3dhyd.get_timeseries_on_points('FRICTION VELOCIT', points2)

        #Plotting Rouse profile against analytical solution

        ws = -1.e-3
        vkarman = 0.4

        z = timeseries_z[:,-1]
        z0 = z[0]
        h = z[-1]-z[0]
        zh = []
        for i in range(len(z)):
            z[i] = z[i] - z0
        for i in range(len(z)):
            zh.append(z[i] / h)
            z[i] = z[i] + (0.01/30.) / (z[-1]-z[0])

        z2 = timeseries_z2[:,-1]
        z02 = z2[0]
        h2 = z2[-1]-z2[0]
        zh2 = []
        for i in range(len(z2)):
            z2[i] = z2[i] - z02
        for i in range(len(z2)):
            zh2.append(z2[i] / h2)

        z3 = timeseries_z3[:,-1]
        z03 = z3[0]
        h3 = z3[-1]-z3[0]
        zh3 = []
        for i in range(len(z3)):
            z3[i] = z3[i] - z03
        for i in range(len(z3)):
            zh3.append(z3[i] / h3)

        ssc = timeseries_conc[:,-1]
        ssc2 = timeseries_conc2[:,-1]
        ssc3 = timeseries_conc3[:,-1]
        Ca = ssc[2]
        Ca2 = ssc2[2]
        Ca3 = ssc3[2]

        Rouse=[]
        for i in range(len(z)-1):
            ssc[i] = ssc[i]/Ca
            Rouse.append(( (z[i]/z[2]) * ( (h-z[2])/(h-z[i]) ) ) ** (ws/(vkarman*ustar[0][-1])))
        Rouse.append(0.)
        Rouse2=[]
        for i in range(len(z2)-1):
            ssc2[i] = ssc2[i]/Ca2
            Rouse2.append(( (z2[i]/z2[2]) * ( (h2-z2[2])/(h2-z2[i]) ) ) ** (ws/(vkarman*ustar2[0][-1])))
        Rouse2.append(0.)
        Rouse3=[]
        for i in range(len(z3)-1):
            ssc3[i] = ssc3[i]/Ca3
            Rouse3.append(( (z3[i]/z3[2]) * ( (h3-z3[2])/(h3-z3[i]) ) ) ** (ws/(vkarman*ustar3[0][-1])))
        Rouse3.append(0.)

        fig, ax = plt.subplots(figsize=(12, 7))

        # Plotting 3d points
        plot1d(ax, ssc, zh,
               plot_label=\
               'Simulated results at point {} at the last time step'\
               .format(points))
        plot1d(ax, Rouse, zh,
               x_label='Normalized suspended concentration [-]',
               y_label='Normalized elevation Z [-]',
               plot_label=\
               'Analytical solution at point {} at the last time step'\
               .format(points))

        ax.legend()

        fig_name = 'img/suspconc_profile'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t3dres,
                   plot_mesh=True,
                   fig_size=(10,1),
                   fig_name='img/mesh')

        # Plotting COH SEDIMENT1 at -1
        vnv_plot2d('COH SEDIMENT1',
                   res_vnv_1_t3dhyd,
                   record=-1,
                   filled_contours=True,
                   cmap_name='viridis',
                   fig_size=(15, 3),
                   fig_name='img/sediment_plan_view')

        # TODO: change cmap
        # Plotting vertical split
        vnv_plot2d(\
                'COH SEDIMENT1',
                res_vnv_1_t3dres,
                poly=[[-2500, 0], [2500, 0]],
                record=-1,
                filled_contours=True,
                fig_size=(12, 7),
                x_label='X (m)',
                y_label='Z elevation (m)',
                fig_name='img/sediment_section')

        # TODO: change cmap
        # Plotting vertical split
        vnv_plot2d(\
                'VELOCITY U',
                res_vnv_1_t3dres,
                poly=[[-2500, 0], [2500, 0]],
                record=-1,
                filled_contours=True,
                fig_size=(12, 7),
                x_label='X (m)',
                y_label='Z elevation (m)',
                fig_name='img/velocityU_section')

        #Comparing tanh prof and normal prof
        fig, ax = plt.subplots(figsize=(12, 7))

        # Plotting 3d points
        plot1d(ax, ssc, zh,
               plot_label=\
               'Results regular vertical mesh at point {} at the last time step'\
               .format(points),marker='p',linestyle='-')
        plot1d(ax, Rouse, zh,
               plot_label=\
               'Analytical solution for regular mesh'\
               .format(points))
        plot1d(ax, ssc2, zh2,
               plot_label=\
               'Results streched vertical mesh at point {} at the last time step'\
               .format(points),marker='p',linestyle='-')

        plot1d(ax, Rouse2, zh2,
               x_label='Normalized suspended concentration [-]',
               y_label='Normalized elevation Z [-]',
               plot_label=\
               'Analytical solution for streched vertical mesh'\
               .format(points))
        ax.legend()

        fig_name = 'img/tanh_profile'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        #Comparing different schemes for diffusion
        fig, ax = plt.subplots(figsize=(12, 7))

        # Plotting 3d points
        plot1d(ax, ssc, zh,
               plot_label=\
               'Results regular vertical mesh at point {} at the last time step'\
               .format(points),marker='p',linestyle='-')
        plot1d(ax, Rouse, zh,
               plot_label=\
               'Analytical solution for regular mesh'\
               .format(points))
        plot1d(ax, ssc3, zh3,
               plot_label=\
               'Results using SCHDTA = 2 point {} at the last time step'\
               .format(points),marker='p',linestyle='-')

        plot1d(ax, Rouse3, zh3,
               x_label='Normalized suspended concentration [-]',
               y_label='Normalized elevation Z [-]',
               plot_label=\
               'Analytical solution for SCHDTA = 2'\
               .format(points))
        ax.legend()

        fig_name = 'img/schdta2_profile'
        print(" "*8+'~> Plotting '+fig_name)
        plt.savefig(fig_name)
        plt.close('all')

        # Closing files
        res_vnv_1_t3dres.close()
        res_vnv_3_t3dres.close()
        res_vnv_5_t3dres.close()
        res_vnv_1_t3dhyd.close()
