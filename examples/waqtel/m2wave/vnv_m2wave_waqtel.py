
"""
Validation script for m2wave
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of m2wave
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 3
        self.tags = ['telemac3d', 'waqtel']

    def _pre(self):
        """
        Defining the studies
        """
        # scalar mode
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_m2wave_waq.cas')
        # parallel mode
        cas = TelemacCas('t3d_m2wave_waq.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_m2wave_waq_par.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Check epsilons
        """
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DHYD',
                            'f2d_m2wave_waq.slf',
                            eps=[2e-4,1e-4,5e-4,1e-4,1.5e-2,1e-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DHYD',
                            'f2d_m2wave_waq.slf',
                            eps=[2e-4,1e-4,5e-4,1e-4,1.5e-2,1e-4])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DHYD',
                            'vnv_2:T3DHYD',
                            eps=[2e-4,1e-4,5e-4,1e-4,1.5e-2,1e-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_m2wave_waq.slf',
                            eps=[3e-4,2e-4,1e-4,1.5e-2,1e-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_m2wave_waq.slf',
                            eps=[3e-4,2e-4,1e-4,1.5e-2,1e-4])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[3e-4,2e-4,1e-4,1.5e-2,1e-4])


    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        # Getting files
        res_file = self.get_study_file('vnv_1:T3DGEO')
        res = TelemacFile(res_file)
        res3_file = self.get_study_file('vnv_1:T3DRES')
        res3 = TelemacFile(res3_file)

        # Plot mesh:
        vnv_plot2d(\
            '', res,
            fig_size=(6, 5),
            record=-1,
            x_factor=1/10000.,
            y_factor=1/10000.,
            x_label='$x/10^4$',
            y_label='$y/10^4$',
            fig_name='img/Mesh',
            plot_mesh=True)

        # Plot bottom:
        vnv_plot2d(\
            'BOTTOM', res,
            fig_size=(8, 6),
            record=-1,
            cbar_label='Bottom elevation (m)',
            x_factor=1/10000.,
            y_factor=1/10000.,
            x_label='$x/10^4$',
            y_label='$y/10^4$',
            fig_name='img/Bathy',
            filled_contours=True)

        vnv_plot2d(\
            'SALINITY', res3,
            fig_size=(8, 6),
            record=-1,
            cbar_label='Salinity (g/L)',
            x_factor=1/10000.,
            y_factor=1/10000.,
            x_label='$x/10^4$',
            y_label='$y/10^4$',
            fig_name='img/sal',
            filled_contours=True,
            plane=res3.nplan-1)

        vnv_plot2d(\
            'TEMPERATURE', res3,
            fig_size=(8, 6),
            record=-1,
            cbar_label='Temperature (deg C)',
            x_factor=1/10000.,
            y_factor=1/10000.,
            x_label='$x/10^4$',
            y_label='$y/10^4$',
            fig_name='img/temp',
            filled_contours=True,
            plane=res3.nplan-1)

        # Closing files
        res.close()
        res3.close()
