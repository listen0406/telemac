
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
        casname='t2d_diffusion_FV.cas'

        #======================================================================
        # LEGACY SCHEME
        cas = TelemacCas(casname, get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME MODEL FOR TRACER DIFFUSION', [1,1])
        self.add_study('leg_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('leg_par', 'telemac2d', casname, cas=cas)
        del cas

        #======================================================================
        # TWO POINT FLUX SCHEME
        cas = TelemacCas(casname, get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME MODEL FOR TRACER DIFFUSION', [2,2])
        self.add_study('tpf_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('tpf_par', 'telemac2d', casname, cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot3d, vnv_plot2d, vnv_plot1d, vnv_plotbar, \
                vnv_plot1d_polylines, vnv_plot1d_history, vnv_plotbar_cpu_times
        from os import path
        import numpy as np
        #======================================================================
        # GET TELEMAC RESULT FILES:
        #
        # Load all results as a list:
        res_list, res_labels = self.get_study_res(module='T2D', whitelist=['seq'])
        geom, _ = self.get_study_res('tpf_seq:T2DGEO', load_bnd=True)
        res,  _ = self.get_study_res('tpf_seq:T2DRES')

        #======================================================================
        # DESCRIPTION PLOTS:
        #
        # Plot mesh
        vnv_plot2d(\
            '',
            geom,
            fig_size=(10, 2),
            fig_name='img/diffusiontracer_mesh0',
            annotate_bnd=True,
            plot_mesh=True)

        #======================================================================
        # PLOT 1D
        records = [0, 1, 2, -1]
        records = range(9)

        for idx, record in enumerate(records):
            vnv_plot1d_polylines(\
                'FREE SURFACE',
                res_list,
                res_labels,
                record=record,
                fig_size=(8, 5),
                y_label='z',
                x_label='x',
                fig_name='img/t2d_diffusiontracer_vf_h_{}'.format(record),
                plot_bottom=True)

#            vnv_plot1d_polylines(\
#                'VELOCITY U',
#                res_list,
#                res_labels,
#                record=record,
#                fig_size=(8, 5),
#                y_label='U',
#                x_label='x',
#                fig_name='img/t2d_diffusiontracer_vf_u_{}'.format(record),
#                plot_bottom=True)

            vnv_plot1d_polylines(\
                'TRACER 1',
                res_list,
                res_labels,
                record=record,
                fig_size=(8, 5),
                y_label='tracer',
                x_label='x',
                fig_name='img/t2d_diffusiontracer_vf_T1_{}'.format(record),
                plot_bottom=True,
                markers=True,
                markevery=15)

            vnv_plot1d_polylines(\
                'TRACER 2',
                res_list,
                res_labels,
                record=record,
                fig_size=(8, 5),
                y_label='tracer',
                x_label='x',
                fig_name='img/t2d_diffusiontracer_vf_T2_{}'.format(record),
                plot_bottom=True,
                markers=True,
                markevery=15)


