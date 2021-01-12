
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
        self.final_time = 20.
        self.nu = 1.

    def _pre(self):
        """
        Defining the studies
        """
        casname='t2d_diffusion_FV.cas'

        #======================================================================
        # EF SCHEME
        cas = TelemacCas('t2d_diffusion_FE.cas', get_dico('telemac2d'))
        cas.set('DURATION', self.final_time)
        cas.set('VELOCITY DIFFUSIVITY', self.nu)
        cas.set('COEFFICIENT FOR DIFFUSION OF TRACERS', [self.nu, self.nu])
        self.add_study('fe_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('fe_par', 'telemac2d', casname, cas=cas)
        del cas

        #======================================================================
        # INRIA LEGACY SCHEME
        cas = TelemacCas(casname, get_dico('telemac2d'))
        cas.set('DURATION', self.final_time)
        cas.set('VELOCITY DIFFUSIVITY', self.nu)
        cas.set('COEFFICIENT FOR DIFFUSION OF TRACERS', [self.nu, self.nu])
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME SCHEME FOR TRACER DIFFUSION', [1,1])
        self.add_study('inr_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('inr_par', 'telemac2d', casname, cas=cas)
        del cas

        #======================================================================
        # TWO POINT FLUX SCHEME
        cas = TelemacCas(casname, get_dico('telemac2d'))
        cas.set('DURATION', self.final_time)
        cas.set('VELOCITY DIFFUSIVITY', self.nu)
        cas.set('COEFFICIENT FOR DIFFUSION OF TRACERS', [self.nu, self.nu])
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME SCHEME FOR TRACER DIFFUSION', [2,2])
        self.add_study('tpf_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('tpf_par', 'telemac2d', casname, cas=cas)
        del cas

        #======================================================================
        # ORTHOGONAL TWO POINT FLUX SCHEME
        cas = TelemacCas(casname, get_dico('telemac2d'))
        cas.set('DURATION', self.final_time)
        cas.set('VELOCITY DIFFUSIVITY', self.nu)
        cas.set('COEFFICIENT FOR DIFFUSION OF TRACERS', [self.nu, self.nu])
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME SCHEME FOR TRACER DIFFUSION', [3,3])
        self.add_study('tpfo_seq', 'telemac2d', casname, cas=cas)
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('tpfo_par', 'telemac2d', casname, cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """
        self.check_epsilons('tpf_seq:T2DRES', 'f2d_flume_tpf.slf', eps=[1e-6])
        self.check_epsilons('tpf_par:T2DRES', 'f2d_flume_tpf.slf', eps=[1e-6])
        self.check_epsilons('tpf_seq:T2DRES', 'tpf_par:T2DRES', eps=[1e-6])

        self.check_epsilons('inr_seq:T2DRES', 'f2d_flume_inr.slf', eps=[1e-6])
        self.check_epsilons('inr_par:T2DRES', 'f2d_flume_inr.slf', eps=[1e-6])
        self.check_epsilons('inr_seq:T2DRES', 'inr_par:T2DRES', eps=[1e-6])

        self.check_epsilons('tpfo_seq:T2DRES', 'f2d_flume_tpfo.slf', eps=[1e-6])
        self.check_epsilons('tpfo_par:T2DRES', 'f2d_flume_tpfo.slf', eps=[1e-6])
        self.check_epsilons('tpfo_seq:T2DRES', 'tpfo_par:T2DRES', eps=[1e-6])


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
        # PLOT 2D
        records = [0, 2, 4, 6, 8, 10, -1]

        for j, res in  enumerate(res_list):
            for idx, record in enumerate(records):
                vnv_plot2d(\
                    'TRACER 1',
                    res,
                    record=record,
                    fig_size=(10, 2),
                    fig_name='img/diffusiontracer_T1_{}_{}'.format(res_labels[j], record),
                    filled_contours=True,
                    plot_mesh=True)

                vnv_plot2d(\
                    'TRACER 2',
                    res,
                    record=record,
                    fig_size=(10, 2),
                    fig_name='img/diffusiontracer_T2_{}_{}'.format(res_labels[j], record),
                    filled_contours=True,
                    plot_mesh=True)

        #======================================================================
        # PLOT 1D
        vnv_plot1d_polylines(\
            'FREE SURFACE',
            res_list,
            res_labels,
            record=-1,
            fig_size=(8, 5),
            y_label='z',
            x_label='x',
            fig_name='img/t2d_diffusiontracer_vf_h_{}'.format(record),
            plot_bottom=True)

        records = range(10)

        for idx, record in enumerate(records):

            T1_ref = reference(T=res_list[0].times[record], nu=self.nu, sol="T1")
            T2_ref = reference(T=res_list[0].times[record], nu=self.nu, sol="T2")

            vnv_plot1d_polylines(\
                'TRACER 1',
                res_list,
                res_labels,
                record=record,
                ref_data=T1_ref,
                ref_label="Reference",
                fig_size=(8, 5),
                y_label='tracer',
                x_label='x',
                ylim=[0,1],
                fig_name='img/t2d_diffusiontracer_vf_T1_{}'.format(record),
                plot_bottom=True,
                markers=True,
                markevery=15)

            vnv_plot1d_polylines(\
                'TRACER 2',
                res_list,
                res_labels,
                ref_data=T2_ref,
                ref_label="Reference",
                record=record,
                fig_size=(8, 5),
                y_label='tracer',
                x_label='x',
                ylim=[0,1],
                fig_name='img/t2d_diffusiontracer_vf_T2_{}'.format(record),
                plot_bottom=True,
                markers=True,
                markevery=15)


def reference(L=20.,T=10.,nu=1.,CFL=0.9,dx=0.025,dt=None,sol="T1"):
    """
    Euler explicit DF resolution of 1D diffusion equation
    """
    if dt is not None:
        dt = min(dt, CFL*dx**2/(2*nu))
    else:
        dt = CFL*dx**2/(2*nu)
    x = np.linspace(0, L, int(L/dx) + 1)
    t = np.linspace(0, T, int(T/dt) + 1)
    nx = len(x)
    nt = len(t)
    u  = np.zeros(nx)
    un = np.zeros(nx)

    for i in range(nx):
        if sol=="T1":
            un[i] = np.exp(-0.5*(x[i] -10.)**2)
        elif sol=="T2":
            if x[i] >= 7.5 and x[i] <=12.5:
                un[i] = 1.
            else:
                un[i] = 0.

    for n in range(nt):
        un[0] = un[1]
        un[-1] = un[-2]
        for i in range(1, nx-1):
            u[i] = un[i] + nu*dt*(un[i-1] - 2.*un[i] + un[i+1])/dx**2
        un = u
    return np.transpose(np.array([x, u]))

