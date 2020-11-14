
"""
Validation script for waq3d_aed2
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
        self.rank = 0
        self.tags = ['telemac3d', 'waqtel', 'aed']

    def _pre(self):
        """
        Defining the studies
        """

        # water quality in 3D - based on AED2
        self.add_study('vnv_1',
                       'telemac3d',
                       't3d_waq3d_aed2.cas')


        # water quality in 3D parallel - based on AED2
        cas = TelemacCas('t3d_waq3d_aed2.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac3d',
                       't3d_waq3d_aed2_par.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T3DRES',
                            'f3d_waq3d_aed2.slf',
                            eps=[1.e-15])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T3DRES',
                            'f3d_waq3d_aed2.slf',
                            eps=[1e-15])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T3DRES',
                            'vnv_2:T3DRES',
                            eps=[1e-15])


    def _post(self):
        """
        Post-treatment processes
        """

        from postel.plot_vnv import vnv_plot2d
        # Getting files
        vnv_1_t3dres = self.get_study_file('vnv_1:T3DRES')
        res = TelemacFile(vnv_1_t3dres)

        #Plotting mesh
        vnv_plot2d('',
                   res,
                   plot_mesh=True,
                   fig_size=(7.5, 7.5),
                   fig_name='img/res_mesh')

        # Plotting 3D mesh section (vertical mesh)
        vnv_plot2d('ELEVATION Z',
                   res,
                   poly=[[0., 0.5], [1., 0.5]],
                   record=-1,
                   plot_mesh=True,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   fig_size=(5, 20),
                   fig_name='img/res_mesh_section')

        # Plotting final condition for phytoplankton (at -1)
#        vnv_plot2d('PHY_grn',
#                   res,
#                   poly=[[0., 0.5], [1., 0.5]],
#                   record=-1,
#                   filled_contours=True,
##                   vmin=6, vmax=26,
#                   x_label='$x$ (m)', y_label='$z$ (m)',
#                   cbar_label='PHY_grn (mmol/m$^3$)',
##                   fig_size=(2, 7.5),
#                   fig_name='img/res_phy')

        # Plotting final condition for silica (SIL_rsi) (at -1)
        vnv_plot2d('SIL_rsi',
                   res,
                   poly=[[0., 0.5], [1., 0.5]],
                   record=-1,
                   filled_contours=True,
#                   vmin=6, vmax=26,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='SIL_rsi (mmol/m$^3$)',
                   fig_size=(5, 12.5),
                   fig_name='img/res_sil')

        # Plotting final condition for oxygen (OXY_oxy) (at -1)
        vnv_plot2d('OXY_oxy',
                   res,
                   poly=[[0., 0.5], [1., 0.5]],
                   record=-1,
                   filled_contours=True,
#                   vmin=6, vmax=26,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='OXY_oxy (mmol/m$^3$)',
                   fig_size=(5, 12.5),
                   fig_name='img/res_oxy')

        # Plotting final condition for methan (CAR_ch4) (at -1)
        vnv_plot2d('CAR_ch4',
                   res,
                   poly=[[0., 0.5], [1., 0.5]],
                   record=-1,
                   filled_contours=True,
#                   vmin=6, vmax=26,
                   x_label='$x$ (m)', y_label='$z$ (m)',
                   cbar_label='CAR_ch4 (mmol/m$^3$)',
                   fig_size=(5, 12.5),
                   fig_name='img/res_ch4')

        res.close()
