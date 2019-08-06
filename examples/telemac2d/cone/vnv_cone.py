
"""
Validation script for cone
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
        self.rank = 1
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        # rotating cone in 2D
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_cone.cas')

        # rotating cone parallel mode
        cas = TelemacCas('t2d_cone.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_cone.cas',
                       cas=cas)
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_cone.slf',
                            eps=[1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-10, 1e-10, 1e-10, 1e-10])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_cone.slf',
                            eps=[1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-4, 1e-10, 1e-4, 1e-10])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-10, 1e-10, 1e-10, 1e-10, \
                                 1e-10, 1e-4, 1e-10, 1e-4, 1e-10])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines, vnv_plotbar
        from os import path
        import numpy as np
        #======================================================================
        # Getting files
        vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
        res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)

        #======================================================================
        # Plotting 1d slice
        res_list = [res_vnv_1_t2dres for i in range(11)]
        var_list = [
            'CHARACT_STRONG',
            'N_SCHEME', 'LIMP N_SCHEME',
            'N_SCHEME   COR1', 'N_SCHEME   COR2',
            'ERIA SCHEME', 'CHARACT_WEAK',
            'PSI_SCHEME', 'LIPS_SCHEME',
            'PSI_SCHEME COR1', 'PSI_SCHEME COR2']
        res_labels = [
            'STRONG CHARACTERISTICS',
            'N', 'N LIPS', 'N PC1', 'N PC2',
            'ERIA', 'WEAK CHARACTERISTICS',
            'PSI', 'PSI LIPS', 'PSI PC1', 'PSI PC2']
        res_labels_short = [
            'SCHAR',
            'N', 'N LIPS', 'N PC1', 'N PC2',
            'ERIA', 'WCHAR',
            'PSI', 'PSI LIPS', 'PSI PC1', 'PSI PC2']

        vnv_plot1d_polylines(\
            var_list, res_list,
            legend_labels=res_labels,
            record=-1,
            fig_size=(8, 6),
            ref_name='ANALYTIC SOL T',
            y_label='tracer',
            x_label='x (m)',
            fig_name='img/figure_1d_T',
            markers=True,
            markevery=15)

        vnv_plot1d_polylines(\
            var_list, res_list,
            legend_labels=res_labels,
            record=1,
            fig_size=(8, 6),
            ref_name='ANALYTIC SOL T',
            y_label='tracer',
            x_label='x (m)',
            fig_name='img/figure_1d_0,5T',
            markers=True,
            markevery=15)

        #======================================================================
        # Plot 2d mesh and boundaries:
        vnv_plot2d(\
            '',
            res_vnv_1_t2dres,
            record=0,
            fig_size=(6, 6),
            fig_name="img/cone_mesh",
            plot_mesh=True)

        #======================================================================
        # Plot 2d maps:
        vnv_plot2d(\
            'ANALYTIC SOL T',
            res_vnv_1_t2dres,
            record=-1,
            fig_size=(10, 8),
            fig_name='img/figure_EX',
            fig_title='EXACT',
            vmin=0.0,
            vmax=1.0,
            nv=11,
            contours=True,
            filled_contours=True)

        for idx, var in enumerate(var_list):
            vnv_plot2d(\
                var,
                res_vnv_1_t2dres,
                record=-1,
                fig_size=(10, 8),
                fig_name='img/figure_{}'.format(res_labels_short[idx]),
                fig_title=res_labels[idx],
                vmin=0.0,
                vmax=1.0,
                nv=11,
                contours=True,
                filled_contours=True)

        #======================================================================
        # Error at final time (computed from mass matrix file):
        #
        # Compute errors at final time for each case:
        errLinf_Ttf_list = []
        errL1_Ttf_list = []
        errL2_Ttf_list = []

        # Mass matrix at final time
        massm_file = path.join(
            self.get_vnv_working_dir('vnv_1'), 'mass_matrix_tf.txt')
        massm = np.genfromtxt(massm_file)

        for idx, var in enumerate(var_list):
            # Linf errors:
            errLinf_Ttf_list.append(self.compute_errors(
                str1='vnv_1:T2DRES',
                var1=var,
                var2='ANALYTIC SOL T',
                record=-1,
                norm='linf'))

            # L1 errors:
            errL1_Ttf_list.append(self.compute_errors(
                str1='vnv_1:T2DRES',
                var1=var,
                var2='ANALYTIC SOL T',
                record=-1,
                norm='l1',
                mass=massm))

            # L2 errors:
            errL2_Ttf_list.append(self.compute_errors(
                str1='vnv_1:T2DRES',
                var1=var,
                var2='ANALYTIC SOL T',
                record=-1,
                norm='l2',
                mass=massm))

        # Bar plots of errors at final time
        errors_T_tf = [errLinf_Ttf_list, errL1_Ttf_list, errL2_Ttf_list]

        vnv_plotbar(\
            errors_T_tf,
            fig_size=(10, 4),
            legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
            x_labels=res_labels_short,
            y_scale='log',
            fig_title='Errors on T at $t=t_f$',
            fig_name="img/t2d_thacker_errors_H_tf")
