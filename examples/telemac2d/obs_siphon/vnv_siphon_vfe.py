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

        # v03c: Method of characteristics
        # Scheme 1 for velocities also called the METHOD OF CHARACTERISTICS
        self.add_study('vnv_v03c-char','telemac2d','t2d_siphon_v03c.cas')

        # v03c: Finite element schemes
        # Scheme 14 for velocities also called the NERD scheme
        self.add_study('vnv_v03c-nerd','telemac2d','t2d_siphon_v03c-nerd.cas')
        # Scheme 15 for velocities also called ERIA scheme
        self.add_study('vnv_v03c-eria','telemac2d','t2d_siphon_v03c-eria.cas')
        # Scheme 5 (with scheme option 4) for velocities also called LIPS scheme
        self.add_study('vnv_v03c-lips','telemac2d','t2d_siphon_v03c-lips.cas')

        # v03c: Finite volume schemes
        # Scheme 1 (kin1) for finite volumes (so-called kinetic scheme order 1)
        self.add_study('vnv_v03c-kin1','telemac2d','t2d_siphon_v03c-kin1.cas')
        # Scheme 1 (kin2) for finite volumes (so-called kinetic scheme order 2)
        self.add_study('vnv_v03c-kin2','telemac2d','t2d_siphon_v03c-kin2.cas')
        # Scheme 5 (hllc) for finite volumes (so-called HLLC scheme)
        self.add_study('vnv_v03c-hllc','telemac2d','t2d_siphon_v03c-hllc.cas')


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
        self.check_epsilons('vnv_v03c-nerd:T2DRES', 'f2d_siphon_v03c-nerd.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])
        self.check_epsilons('vnv_v03c-eria:T2DRES', 'f2d_siphon_v03c-eria.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])
        self.check_epsilons('vnv_v03c-lips:T2DRES', 'f2d_siphon_v03c-lips.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])
        self.check_epsilons('vnv_v03c-kin1:T2DRES', 'f2d_siphon_v03c-kin1.slf',
                            eps=[1e-5, 1e-5, 2e-5, 8e-5, 1e-15])
        self.check_epsilons('vnv_v03c-kin2:T2DRES', 'f2d_siphon_v03c-kin2.slf', eps=[1e-8])
        self.check_epsilons('vnv_v03c-hllc:T2DRES','f2d_siphon_v03c-hllc.slf',
                            eps=[1e-10, 1e-10, 1e-15, 1e-5, 1e-15])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot1d_history

        res_vnv_v03c_t2dgeo = TelemacFile(self.get_study_file('vnv_v03c-char:T2DGEO'),self.get_study_file('vnv_v03c-char:T2DCLI'))
        res_vnv_v03c_char_t2dres = TelemacFile(self.get_study_file('vnv_v03c-char:T2DRES'))
        res_vnv_v03c_nerd_t2dres = TelemacFile(self.get_study_file('vnv_v03c-nerd:T2DRES'))
        res_vnv_v03c_eria_t2dres = TelemacFile(self.get_study_file('vnv_v03c-eria:T2DRES'))
        res_vnv_v03c_lips_t2dres = TelemacFile(self.get_study_file('vnv_v03c-lips:T2DRES'))
        res_vnv_v03c_kin1_t2dres = TelemacFile(self.get_study_file('vnv_v03c-kin1:T2DRES'))
        res_vnv_v03c_kin2_t2dres = TelemacFile(self.get_study_file('vnv_v03c-kin2:T2DRES'))
        res_vnv_v03c_hllc_t2dres = TelemacFile(self.get_study_file('vnv_v03c-hllc:T2DRES'))


        """
        #----------------------------------------------------------------------
        # get a list of all sequential results:
        v03c_resef = []
        v03c_resvf = []
        v03c_labef = []
        v03c_labvf = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['char']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_resef.append(TelemacFile(file))
                v03c_labef.append('CHAR')
                v03c_resvf.append(TelemacFile(file))
                v03c_labvf.append('CHAR')
            if name.split('-')[-1] in ['nerd','eria','lips']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_resef.append(TelemacFile(file))
                v03c_labef.append(name.split('-')[-1].upper())
            if name.split('-')[-1] in ['kin1','kni2','hllc','waf1']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_resvf.append(TelemacFile(file))
                v03c_labvf.append(name.split('-')[-1].upper())

        #Plotting time series v03c - elements finis
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_resef,
            legend_labels=v03c_labef,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/EFSchemeTimeseries_v03c',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #Plotting time series v03c - volumes finis
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_resvf,
            legend_labels=v03c_labvf,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/VFSchemeTimeseries_v03c',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )
        """
        #----------------------------------------------------------------------
        # Sheme NERD vs CHAR
        v03c_res_nerd = []
        v03c_lab_nerd = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['char', 'nerd']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_nerd.append(TelemacFile(file))
                v03c_lab_nerd.append(name.split('-')[-1].upper())

        #Plotting time series v03c - NERD vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_nerd,
            legend_labels=v03c_lab_nerd,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_NERD',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #----------------------------------------------------------------------
        # Sheme ERIA vs CHAR
        v03c_res_eria = []
        v03c_lab_eria = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['nerd', 'eria']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_eria.append(TelemacFile(file))
                v03c_lab_eria.append(name.split('-')[-1].upper())

        #Plotting time series v03c - ERIA vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_eria,
            legend_labels=v03c_lab_eria,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_ERIA',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #----------------------------------------------------------------------
        # Sheme LIPS vs CHAR
        v03c_res_lips = []
        v03c_lab_lips = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['nerd', 'lips']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_lips.append(TelemacFile(file))
                v03c_lab_lips.append(name.split('-')[-1].upper())

        #Plotting time series v03c - LIPS vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_lips,
            legend_labels=v03c_lab_lips,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_LIPS',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #----------------------------------------------------------------------
        # Sheme KIN1 vs CHAR
        v03c_res_kin1 = []
        v03c_lab_kin1 = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['nerd', 'kin1']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_kin1.append(TelemacFile(file))
                v03c_lab_kin1.append(name.split('-')[-1].upper())

        #Plotting time series v03c - KIN1 vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_kin1,
            legend_labels=v03c_lab_kin1,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_KIN1',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #----------------------------------------------------------------------
        # Sheme KIN2 vs CHAR
        v03c_res_kin2 = []
        v03c_lab_kin2 = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['nerd', 'kin2']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_kin2.append(TelemacFile(file))
                v03c_lab_kin2.append(name.split('-')[-1].upper())

        #Plotting time series v03c - KIN2 vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_kin2,
            legend_labels=v03c_lab_kin2,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_KIN2',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )

        #----------------------------------------------------------------------
        # Sheme HLLC vs CHAR
        v03c_res_hllc = []
        v03c_lab_hllc = []
        for name, study in self.studies.items():
            if name.split('-')[-1] in ['nerd', 'hllc']:
                file = self.get_study_file(name + ':T2DRES')
                v03c_res_hllc.append(TelemacFile(file))
                v03c_lab_hllc.append(name.split('-')[-1].upper())

        #Plotting time series v03c - HLLC vs CHAR
        vnv_plot1d_history(\
            'FREE SURFACE',
            v03c_res_hllc,
            legend_labels=v03c_lab_hllc,
            points_labels=['at the sink (left)','at the source (right)'],
            points=[[100,90],[410,100]],
            fig_size=(10, 4),
            fig_name='img/SchemeTimeseries_v03c_HLLC',
            #fig_title='FREE SURFACE',
            x_label='t (s) ',
            y_label='Free surface (m)',
            xlim=[0., 6000],
            ylim=[1.5, 4.5]
        )


        #----------------------------------------------------------------------
        # Closing files
        res_vnv_v03c_t2dgeo.close()
        res_vnv_v03c_char_t2dres.close()
        res_vnv_v03c_nerd_t2dres.close()
        res_vnv_v03c_eria_t2dres.close()
        res_vnv_v03c_lips_t2dres.close()
        res_vnv_v03c_kin1_t2dres.close()
        res_vnv_v03c_kin2_t2dres.close()
        res_vnv_v03c_hllc_t2dres.close()
