
"""
Validation script for dragforce
"""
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
        self.rank = 3
        self.tags = ['telemac2d','khione']

    def _pre(self):
        """
        Defining the studies
        """

        # turbulence model 0
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_turbulence.cas')

        # turbulence model 0 (parallel)
        cas = TelemacCas('t2d_turbulence.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_turbulence_par.cas',
                       cas=cas)

        # turbulence model 1
        cas = TelemacCas('t2d_turbulence.cas', get_dico('telemac2d'))
        ice_cas = TelemacCas('ice_turbulence.cas', get_dico('khione'))
        ice_cas.set('MODEL FOR ESTIMATION OF TURBULENCE PARAMETERS',1)
        ice_steering = 'ice_turbulence1.cas'
        ice_cas.write(ice_steering)
        cas.set('KHIONE STEERING FILE',ice_steering)

        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_turbulence1.cas',
                       cas=cas)

        # turbulence model 1 (parallel)
        cas = TelemacCas('t2d_turbulence.cas', get_dico('telemac2d'))
        cas.set('KHIONE STEERING FILE',ice_steering)
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_turbulence1_par.cas',
                       cas=cas)

#        # turbulence model 2
#        cas = TelemacCas('t2d_turbulence.cas', get_dico('telemac2d'))
#        ice_steering = 'ice_turbulence2.cas'
#        cas.set('KHIONE STEERING FILE',ice_steering)
#        ice_cas.set('MODEL FOR ESTIMATION OF TURBULENCE PARAMETERS',2)
#        ice_cas.write(ice_steering)
#        self.add_study('vnv_5',
#                       'telemac2d',
#                       't2d_turbulence.cas')
#
#        # turbulence model 2 (parallel)
#        cas = TelemacCas('t2d_turbulence.cas', get_dico('telemac2d'))
#        ice_steering = 'ice_turbulence2.cas'
#        cas.set('KHIONE STEERING FILE',ice_steering)
#        ice_cas.set('MODEL FOR ESTIMATION OF TURBULENCE PARAMETERS',2)
#        ice_cas.write(ice_steering)
#        cas.set('PARALLEL PROCESSORS', 4)
#
#        self.add_study('vnv_6',
#                       'telemac2d',
#                       't2d_turbulence_par.cas',
#                       cas=cas)
        del cas
        del ice_cas


    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d,vnv_plot1d_polylines
        result, _ = self.get_study_res('vnv_1:T2DRES',load_bnd=True)
        res, _ = self.get_study_res('vnv_3:T2DRES')

        #Plotting the mesh
        vnv_plot2d(\
            '',
            result,
            plot_mesh=True,
            annotate_bnd=False,
            fig_size=(14, 2.5),
            fig_name='img/mesh')

        #Plotting the boundary conditions
        vnv_plot2d(\
            '',
            result,
            plot_mesh=True,
            annotate_bnd=True,
            fig_size=(14, 2.5),
            fig_name='img/bdc')

        # Plotting profiles
        vnv_plot1d_polylines(\
            'FREE SURFACE',
            result,
            legend_labels='free surface',
            record=-1,
            poly=[[0., 75.], [10000., 75.]],
            poly_number=[50],
            fig_size=(10, 3),
            y_label='$z$ $(m)$',
            x_label='$x$ $(m)$',
            fig_name='img/profile_elevation',
            plot_bottom=True)

        #Plotting turbulent energy
        vnv_plot2d(\
            'TURBULENT ENERG.',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/kt2d',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='K - T2D (J/kg)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'DISSIPATION',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/epst2d',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='Eps - T2D (W/kg)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'VISCOSITY',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/visct2d',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='Viscosity - T2D (m$^2$/s)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'K',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/kice',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='K - Khione (J/kg)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'EPS',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/epsice',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='Eps - Khione (W/kg)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'NUT',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/viscice',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='Viscosity - Khione (m$^2$/s)')

        #Plotting turbulent energy
        vnv_plot2d(\
            'ALP',
            res,
            record=-1,
            filled_contours=True,
            fig_size=(14, 2.5),
            fig_name='img/alpha',
            x_label='$x$ (m)',
            y_label='$y$ (m)',
            cbar_label='Alpha - Khione (-)')
