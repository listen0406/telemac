
"""
Validation script for recirculation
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
        self.tags = ['telemac3d']

    def _pre(self):
        """
        Defining the studies
        """

        # recirculation case 1 scalar mode
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_recirc-case1.cas')

        # recirculation case 1 parallel mode
        cas = TelemacCas('t3d_recirc-case1.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_recirc-case1_par.cas',
                       cas=cas)

        # recirculation case 2 scalar mode
        self.add_study('vnv_3',
                       'telemac3d',
                       't3d_recirc-case2.cas')

        # recirculation case 2 parallel mode
        cas = TelemacCas('t3d_recirc-case2.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac3d',
                       't3d_recirc-case2_par.cas',
                       cas=cas)

       # recirculation case 3 scalar mode
        self.add_study('vnv_5',
                       'telemac3d',
                       't3d_recirc-case3.cas')

        # recirculation case 3 parallel mode
        cas = TelemacCas('t3d_recirc-case3.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_6',
                       'telemac3d',
                       't3d_recirc-case3_par.cas',
                       cas=cas)

       # recirculation case 4 scalar mode
        self.add_study('vnv_7',
                       'telemac3d',
                       't3d_recirc-case4.cas')

        # recirculation case 4 parallel mode
        cas = TelemacCas('t3d_recirc-case4.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_8',
                       'telemac3d',
                       't3d_recirc-case4_par.cas',
                       cas=cas)

        # recirculation case 1 scalar mode - no recirculation
        cas = TelemacCas('t3d_recirc-case1.cas', get_dico('telemac3d'))
        cas.remove('RECIRCULATION DATA FILE')

        self.add_study('vnv_9',
                       'telemac3d',
                       't3d_recirc-case1_norecirc.cas',
                       cas=cas)

        # recirculation case 2 scalar mode - no recirculation
        cas = TelemacCas('t3d_recirc-case2.cas', get_dico('telemac3d'))
        cas.remove('RECIRCULATION DATA FILE')

        self.add_study('vnv_10',
                       'telemac3d',
                       't3d_recirc-case2_norecirc.cas',
                       cas=cas)

        # recirculation case 3 scalar mode - no recirculation
        cas = TelemacCas('t3d_recirc-case3.cas', get_dico('telemac3d'))
        cas.remove('RECIRCULATION DATA FILE')

        self.add_study('vnv_11',
                       'telemac3d',
                       't3d_recirc-case3_norecirc.cas',
                       cas=cas)

        # recirculation case 4 scalar mode - no recirculation
        cas = TelemacCas('t3d_recirc-case4.cas', get_dico('telemac3d'))
        cas.remove('RECIRCULATION DATA FILE')

        self.add_study('vnv_12',
                       'telemac3d',
                       't3d_recirc-case4_norecirc.cas',
                       cas=cas)
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_recirc-case1.slf',
                            eps=[1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_recirc-case1.slf',
                            eps=[1.E-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[1.E-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T3DRES',
                            'f3d_recirc-case2.slf',
                            eps=[1.E-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T3DRES',
                            'f3d_recirc-case2.slf',
                            eps=[1.E-11])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_3:T3DRES',
                            'vnv_4:T3DRES',
                            eps=[1.E-11])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T3DRES',
                            'f3d_recirc-case3.slf',
                            eps=[1.E-10])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:T3DRES',
                            'f3d_recirc-case3.slf',
                            eps=[1.E-10])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_5:T3DRES',
                            'vnv_6:T3DRES',
                            eps=[1.E-10])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_7:T3DRES',
                            'f3d_recirc-case4.slf',
                            eps=[1.E-12])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_8:T3DRES',
                            'f3d_recirc-case4.slf',
                            eps=[1.E-12])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_7:T3DRES',
                            'vnv_8:T3DRES',
                            eps=[1.E-12])

    def _post(self):
        """
        Post-treatment processes
        """

        from postel.plot_vnv import vnv_plot2d
        # Getting files
        res_vnv_1_t3dgeo, _ = self.get_study_res('vnv_1:T3DGEO', load_bnd=True, module="T3D")

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_1_t3dgeo,
                   plot_mesh=True,
                   fig_size=(8, 8),
                   fig_name='img/Mesh1H',
                   annotate_bnd=True)

        res_vnv_3_t3dgeo, _ = self.get_study_res('vnv_3:T3DGEO', load_bnd=True, module="T3D")

        #Plotting mesh
        vnv_plot2d('',
                   res_vnv_3_t3dgeo,
                   plot_mesh=True,
                   fig_size=(8, 2.5),
                   fig_name='img/Mesh2H',
                   annotate_bnd=True)

        vnv_9_t3dres = self.get_study_file('vnv_9:T3DRES')
        res = TelemacFile(vnv_9_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 8),
                   vmax=80., vmin=0.,
                   fig_name='img/case1_surface_tracer_no_recirculation')
        res.close()

        vnv_1_t3dres = self.get_study_file('vnv_1:T3DRES')
        res = TelemacFile(vnv_1_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 8),
                   vmax=80., vmin=0.,
                   fig_name='img/case1_surface_tracer_recirculation')
        res.close()

        vnv_10_t3dres = self.get_study_file('vnv_10:T3DRES')
        res = TelemacFile(vnv_10_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=25., vmin=0.,
                   fig_name='img/case2_surface_tracer_no_recirculation')
        res.close()

        vnv_3_t3dres = self.get_study_file('vnv_3:T3DRES')
        res = TelemacFile(vnv_3_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=25., vmin=0.,
                   fig_name='img/case2_surface_tracer_recirculation')
        res.close()

        vnv_11_t3dres = self.get_study_file('vnv_11:T3DRES')
        res = TelemacFile(vnv_11_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=24., vmin=0.,
                   fig_name='img/case3_surface_tracer_no_recirculation')
        res.close()

        vnv_5_t3dres = self.get_study_file('vnv_5:T3DRES')
        res = TelemacFile(vnv_5_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=24., vmin=0.,
                   fig_name='img/case3_surface_tracer_recirculation')
        res.close()

        vnv_12_t3dres = self.get_study_file('vnv_12:T3DRES')
        res = TelemacFile(vnv_12_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=4.5, vmin=0.,
                   fig_name='img/case4_surface_tracer_no_recirculation')
        res.close()

        vnv_7_t3dres = self.get_study_file('vnv_7:T3DRES')
        res = TelemacFile(vnv_7_t3dres)

        # Plotting horizontal split
        vnv_plot2d('Trace',
                   res,
                   plane=res.nplan-1,
                   record=-1,
                   cbar_label='Tracer concentration (mg/l)',
                   filled_contours=True,
                   fig_size=(10, 3),
                   vmax=4.5, vmin=0.,
                   fig_name='img/case4_surface_tracer_recirculation')
        res.close()

        # Closing files
        res_vnv_1_t3dgeo.close()
        res_vnv_3_t3dgeo.close()
