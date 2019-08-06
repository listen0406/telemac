"""
Validation script for thacker (planar surface in a paraboloid)
"""
import os
from os import path
from vvytel.vnv_study import AbstractVnvStudy
from vvytel.vnv_tools import compute_diff, compute_norm
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from pretel.stbtel_refine import run_refine
from config import CFGS

class VnvStudy(AbstractVnvStudy):
    """
    Class for verification of thacker (planar surface in a paraboloid)

    """
    def _init(self):
        """
        Defining general parameters
        """
        self.rank = 13
        self.tags = ['telemac2d']
        self.refinement_levels = 5
        self.time_period = 4.4857
        self.time_coef = 2.
        self.temporary_files = []

    def _pre(self):
        """
        Defining the studies
        """
        # get TELEMAC root directory:
        root_dir = CFGS.get_root()

        # geometry files for first case
        geo_file = "geo-thacker_0.slf"
        bnd_file = "geo-thacker_0.cli"

        # set base study:
        cas = TelemacCas('t2d_thacker-cin1.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', geo_file)
        cas.set('BOUNDARY CONDITIONS FILE', bnd_file)
        cas.set('DURATION', self.time_period/self.time_coef)
        self.add_study('cin1_mesh0', 'telemac2d', 't2d_thacker-cin1.cas', cas=cas)

        # Generate refined geometries:
        input_file = geo_file

        for i in range(self.refinement_levels):
            # refine previous mesh
            output_file = 'geo-thacker_{}'.format(i+1)
            run_refine(input_file, output_file, root_dir, bnd_file)

            self.temporary_files.append(output_file+".slf")
            self.temporary_files.append(output_file+".cli")

            # add cin1_i run
            cas.set('GEOMETRY FILE', output_file+".slf")
            cas.set('BOUNDARY CONDITIONS FILE', output_file+".cli")
            self.add_study('cin1_mesh{}'.format(i+1), 'telemac2d',
                           't2d_thacker-cin1.cas', cas=cas)

            # reset input mesh for next refinment
            input_file = output_file+".slf"
            bnd_file = 'geo-thacker_{}.cli'.format(i+1)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """
        #TODO: Check convergence slope

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_convergence
        import numpy as np
        #======================================================================
        # GET TELEMAC RESULT FILES:
        #
        # Load all results as a list:
        res_list, res_labels = self.get_study_res()

        #======================================================================
        # PLOT MESHES:
        #
        for idx, res in enumerate(res_list):
            vnv_plot2d('', res,
                record=0,
                fig_size=(6, 6),
                fig_name="img/mesh_{}".format(idx),
                plot_mesh=True)

        #======================================================================
        # COMPUTE ERRORS AT FNAL TIME:
        #
        #----------------------------------------------------------------------
        # CASE I: error computed with analytic solution on each mesh
        #
        # Build abscissa of convergence plot:
        absc = []
        for idx, res in enumerate(res_list):
            absc.append(np.sqrt(res.npoin2))

        # Compute errors at final time:
        errLinf_Htf_list = []
        errLinf_Utf_list = []
        errLinf_Vtf_list = []

        errL1_Htf_list = []
        errL1_Utf_list = []
        errL1_Vtf_list = []

        errL2_Htf_list = []
        errL2_Utf_list = []
        errL2_Vtf_list = []

        for name, study in self.studies.items():
            # Mass matrix at final time
            massm_file = path.join(
                self.get_vnv_working_dir(name),'mass_matrix_tf.txt')
            massm = np.genfromtxt(massm_file)

            # Linf errors:
            errLinf_Htf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='WATER DEPTH',
                var2='ANALYTIC SOL H',
                record=-1,
                norm='linf'))

            errLinf_Utf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY U',
                var2='ANALYTIC SOL U',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='linf'))

            errLinf_Vtf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY V',
                var2='ANALYTIC SOL V',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='linf'))

            # L1 errors:
            errL1_Htf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='WATER DEPTH',
                var2='ANALYTIC SOL H',
                record=-1,
                norm='l1',
                mass=massm))

            errL1_Utf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY U',
                var2='ANALYTIC SOL U',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='l1',
                mass=massm))

            errL1_Vtf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY V',
                var2='ANALYTIC SOL V',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='l1',
                mass=massm))

            # L2 errors:
            errL2_Htf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='WATER DEPTH',
                var2='ANALYTIC SOL H',
                record=-1,
                norm='l2',
                mass=massm))

            errL2_Utf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY U',
                var2='ANALYTIC SOL U',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='l2',
                mass=massm))

            errL2_Vtf_list.append(self.compute_errors(
                str1=name+':T2DRES',
                var1='VELOCITY V',
                var2='ANALYTIC SOL V',
                var3='WATER DEPTH',
                var4='ANALYTIC SOL H',
                record=-1,
                norm='l2',
                mass=massm))

        errors_H_tf = [errLinf_Htf_list, errL1_Htf_list, errL2_Htf_list]
        errors_U_tf = [errLinf_Utf_list, errL1_Utf_list, errL2_Utf_list]
        errors_V_tf = [errLinf_Vtf_list, errL1_Vtf_list, errL2_Vtf_list]

        # COnvergence plots:
        vnv_plot1d_convergence(absc, errors_H_tf,
            fig_size=(8, 4),
            legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
            y_label='$E_i/E_0$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='KIN1 Scheme - Errors on H at $t=T/{}$'\
            .format(int(self.time_coef)),
            fig_name="img/t2d_thacker_cin1_convergence_H")

        vnv_plot1d_convergence(absc, errors_U_tf,
            fig_size=(8, 4),
            legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
            y_label='$E_i/E_0$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='KIN1 Scheme - Errors on HU at $t=T/{}$'\
            .format(int(self.time_coef)),
            fig_name="img/t2d_thacker_cin1_convergence_U")

        vnv_plot1d_convergence(absc, errors_V_tf,
            fig_size=(8, 4),
            legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
            y_label='$E_i/E_0$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='KIN1 Scheme - Errors on HV at $t=T/{}$'\
            .format(int(self.time_coef)),
            fig_name="img/t2d_thacker_cin1_convergence_V")

        #----------------------------------------------------------------------
        # CASE II: error computed with analytic solution on fine mesh
        #  -> this case require interpolation of results on the fine mesh.
        #  -> We use linear interpolation of matplotlib mtri.
        #  -> This method only works for P1 FE method
        #  -> This method is avaible in Telemac2d sources for direct computation
        #     within TELEMAC. See convergence example for more details.
        #TODO:
