
"""
Validation script for cone
"""
import os
import matplotlib.tri as mtri
from os import path
from vvytel.vnv_study import AbstractVnvStudy
from vvytel.vnv_tools import compute_norm, compute_diff
from execution.telemac_cas import TelemacCas, get_dico
from pretel.stbtel_refine import run_refine
from postel.plot_vnv import *
from config import CFGS

class VnvStudy(AbstractVnvStudy):
    """
    Class for mesh convergence of cone 
    """

    def _init(self):
        """
        Defines the general parameters
        """
        self.rank = 13
        self.tags = ['telemac2d']
        self.refinement_levels = 3
        self.temporary_files = []
        self.time_period = 6.283185308

    def _pre(self):
        """
        Defining the studies
        """
        # get TELEMAC root directory:
        root_dir = CFGS.get_root()

        # geometry files for first case
        geo_file = "geo_cone_0.slf"
        bnd_file = "geo_cone_0.cli"

        # set base study:
        cas = TelemacCas('t2d_cone.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', geo_file)
        cas.set('BOUNDARY CONDITIONS FILE', bnd_file)

        cas.set('TIME STEP', self.time_period/64.)
        cas.set('NUMBER OF TIME STEPS', 32) #1/2 of rotation
        cas.set('GRAPHIC PRINTOUT PERIOD', 32)
        cas.set('LISTING PRINTOUT PERIOD', 32)

        #DURATION                        = 10.
        #DESIRED COURANT NUMBER          = 0.9
        #VARIABLE TIME-STEP              = YES
        
        self.add_study('cone_mesh0', 'telemac2d', 't2d_cone.cas', cas=cas)

        # Generate refined geometries:
        input_file = geo_file

        for i in range(self.refinement_levels):
            # refine previous mesh
            output_file = 'geo_cone_{}'.format(i+1)
            run_refine(input_file, output_file, root_dir, bnd_file)

            self.temporary_files.append(output_file+".slf")
            self.temporary_files.append(output_file+".cli")

            # add cin1_i run
            cas.set('GEOMETRY FILE', output_file+".slf")
            cas.set('BOUNDARY CONDITIONS FILE', output_file+".cli")
            self.add_study('cone_mesh{}'.format(i+1), 'telemac2d',
                           't2d_cone.cas', cas=cas)

            # reset input mesh for next refinment
            input_file = output_file+".slf"
            bnd_file = 'geo_cone_{}.cli'.format(i+1)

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
        #======================================================================
        # GET TELEMAC RESULT FILES:
        # 
        # Load all results as a list:
        res_list, res_labels = self.get_study_res()
        var_list = [
            'CHARACT_STRONG',
            'N_SCHEME', 'LIMP N_SCHEME',
            'N_SCHEME   COR1', 'N_SCHEME   COR2',
            'ERIA SCHEME', 'CHARACT_WEAK',
            'PSI_SCHEME', 'LIPS_SCHEME',
            'PSI_SCHEME COR1', 'PSI_SCHEME COR2']
        res_labels_short = [
            'SCHAR',
            'N', 'N LIPS', 'N PC1', 'N PC2',
            'ERIA', 'WCHAR',
            'PSI', 'PSI LIPS', 'PSI PC1', 'PSI PC2']

        #======================================================================
        # PLOT MESHES:
        # 
        for i, res in enumerate(res_list):
            vnv_plot2d('', res,
                record=0,
                fig_size=(6, 6),
                fig_name="img/mesh_{}".format(i),
                plot_mesh=True)

        #======================================================================
        # COMPUTE ERRORS AT FNAL TIME:
        # 
        CASE = 2
        #
        #----------------------------------------------------------------------
        # CASE I: error is computed with analytic solution on each mesh
        #
        if CASE == 1:
            # Build abscissa of convergence plot:
            absc = []
            for i, res in enumerate(res_list):
                absc.append(np.sqrt(res.npoin2))

            # Error lists of all tracers
            errors_Linf_vars = []
            errors_L1_vars = []
            errors_L2_vars = []

            # Loop over tracers:
            for i, var in enumerate(var_list):
                # Error lists (Linf, L1, L2) of one tracer
                errLinf_T_list = []
                errL1_T_list = []
                errL2_T_list = []

                # Loop over refinment increments
                for j, res in enumerate(res_list):
                    name = res_labels[j].lower()

                    # Mass matrix at final time
                    massm_file = path.join(
                        self.get_vnv_working_dir(name),'mass_matrix_tf.txt')
                    massm = np.genfromtxt(massm_file)

                    # Linf errors:
                    errLinf_T_list.append(self.compute_errors(
                        res1=res,
                        var1=var,
                        var2='ANALYTIC SOL T',
                        record=-1,
                        norm='linf'))

                    # L1 errors:
                    errL1_T_list.append(self.compute_errors(
                        res1=res,
                        var1=var,
                        var2='ANALYTIC SOL T',
                        record=-1,
                        norm='l1',
                        mass=massm))

                    # L2 errors:
                    errL2_T_list.append(self.compute_errors(
                        res1=res,
                        var1=var,
                        var2='ANALYTIC SOL T',
                        record=-1,
                        norm='l2',
                        mass=massm))

                errors_T = [errLinf_T_list, errL1_T_list, errL2_T_list]
                errors_Linf_vars.append(errLinf_T_list)
                errors_L1_vars.append(errL1_T_list)
                errors_L2_vars.append(errL2_T_list)

                # Convergence plots for each variables:
                vnv_plot1d_convergence(absc, errors_T,
                    fig_size=(8, 4),
                    legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
                    y_label='$E_i/E_0$',
                    x_label='$\\sqrt{N_i/N_0}$',
                    fig_title='{} Scheme - Errors on T at $t=T$'\
                    .format(res_labels_short[i]),
                    fig_name="img/t2d_cone_convergence_T_{}"\
                    .format(res_labels_short[i]))

        #----------------------------------------------------------------------
        # CASE II: error is computed with analytic solution on fine mesh
        #
        #  -> This method require interpolation of results on the fine mesh.
        #  -> Linear interpolation of mtri is used.
        #  -> This method is avaible in Telemac2d sources for direct computation
        #     within TELEMAC. See convergence example for more details.
        #
        if CASE == 2:
            # Build abscissa of convergence plot:
            absc = []
            for i, res in enumerate(res_list):
                absc.append(np.sqrt(res.npoin2))

            # Error lists of all tracers
            errors_Linf_vars = []
            errors_L1_vars = []
            errors_L2_vars = []

            # Loop over tracers:
            for i, var in enumerate(var_list):
                # Error lists (Linf, L1, L2) of one tracer
                errLinf_T_list = []
                errL1_T_list = []
                errL2_T_list = []

                # Loop over refinment increments
                for j, res in enumerate(res_list):
                    name = res_labels[j].lower()
                    name_fine = res_labels[-1].lower()

                    # Mass matrix of fine mesh
                    massm_file = path.join(
                        self.get_vnv_working_dir(name_fine),'mass_matrix_tf.txt')
                    massm = np.genfromtxt(massm_file)

                    # Interpolation on fine mesh
                    res_fine = res_list[-1]
                    data = res.get_data_value(var, -1) 
                    data_interp = mtri.LinearTriInterpolator(res.tri, data)
                    data_fine = data_interp(res_fine.tri.x, res_fine.tri.y)
                    ref_fine = res_fine.get_data_value('ANALYTIC SOL T', -1)
                    diff = compute_diff(data_fine, ref_fine, relative=False)
                    # Linf errors:
                    err = compute_norm(diff, norm='linf', mass=massm)
                    errLinf_T_list.append(err)
                    # L1 errors:
                    err = compute_norm(diff, norm='l1', mass=massm)
                    errL1_T_list.append(err)
                    # L2 errors:
                    err = compute_norm(diff, norm='l2', mass=massm)
                    errL2_T_list.append(err)

                errors_T = [errLinf_T_list, errL1_T_list, errL2_T_list]
                errors_Linf_vars.append(errLinf_T_list)
                errors_L1_vars.append(errL1_T_list)
                errors_L2_vars.append(errL2_T_list)

                # Convergence plots for each variables:
                vnv_plot1d_convergence(absc, errors_T,
                    fig_size=(8, 4),
                    legend_labels=['$L_\\infty$', '$L_1$', '$L_2$'],
                    y_label='$E_i/E_0$',
                    x_label='$\\sqrt{N_i/N_0}$',
                    fig_title='{} Scheme - Errors on T at $t=T$'\
                    .format(res_labels_short[i]),
                    fig_name="img/t2d_cone_convergence_T_{}"\
                    .format(res_labels_short[i]))

        #----------------------------------------------------------------------
        # Convergence plot for all variables:
        #
        vnv_plot1d_convergence(absc, errors_Linf_vars,
            fig_size=(9, 5),
            legend_labels=res_labels_short,
            y_label='$E_i$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='Errors $L_\\infty$ on T at $t=T$'\
            .format(res_labels_short[i]),
            y_relative=False,
            plot_firstorder_slope=False,
            plot_secondorder_slope=False,
            fig_name="img/t2d_cone_convergence_Linf_T_allvars")

        vnv_plot1d_convergence(absc, errors_L1_vars,
            fig_size=(9, 5),
            legend_labels=res_labels_short,
            y_label='$E_i$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='Errors $L1$ on T at $t=T$'\
            .format(res_labels_short[i]),
            y_relative=False,
            plot_firstorder_slope=False,
            plot_secondorder_slope=False,
            fig_name="img/t2d_cone_convergence_L1_T_allvars")

        vnv_plot1d_convergence(absc, errors_L2_vars,
            fig_size=(9, 5),
            legend_labels=res_labels_short,
            y_label='$E_i$',
            x_label='$\\sqrt{N_i/N_0}$',
            fig_title='Errors $L2$ on T at $t=T$'\
            .format(res_labels_short[i]),
            y_relative=False,
            plot_firstorder_slope=False,
            plot_secondorder_slope=False,
            fig_name="img/t2d_cone_convergence_L2_T_allvars")

