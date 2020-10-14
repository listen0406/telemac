
"""
Validation script for bosse-t2d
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
        self.tags = ['telemac2d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # Flume_bc scalar mode T2D+GAI
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_flume_bc.cas')


        # Flume_bc parallel mode T2D+GAI
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_flume_bc_par.cas',
                       cas=cas)

        # Multi class scalar
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        sed_cas = TelemacCas('gai_flume_bc.cas', get_dico('gaia'))
        sed_cas.set('CLASSES SEDIMENT DIAMETERS',[2e-4,4e-4])
        sed_cas.set('CLASSES TYPE OF SEDIMENT',['NCO','NCO'])
        sed_cas.set('CLASSES SEDIMENT DENSITY',[2650.,2650.])
        sed_cas.set('CLASSES INITIAL FRACTION',[0.4,0.6])
        sed_cas.write('gai_tmp.cas')
        cas.set('GAIA STEERING FILE','gai_tmp.cas')

        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_flume_bc_multi.cas',
                       cas=cas)

        # Multi class parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_flume_bc_multi_par.cas',
                       cas=cas)

        # Bedload boundary file scalar
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        sed_cas = TelemacCas('gai_flume_bc.cas', get_dico('gaia'))
        sed_cas.set('BEDLOAD BOUNDARIES FILE','flume_bc.lqd')
        sed_cas.write('gai_tmp.cas')
        cas.set('GAIA STEERING FILE','gai_tmp.cas')

        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_flume_bc_bbf.cas',
                       cas=cas)

        # Bedload boundary file parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_flume_bc_bbf_par.cas',
                       cas=cas)

        # Bedload boundary file + multiclass scalar
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        sed_cas = TelemacCas('gai_flume_bc.cas', get_dico('gaia'))
        sed_cas.set('BEDLOAD BOUNDARIES FILE','flume_bc.lqd')
        sed_cas.set('CLASSES SEDIMENT DIAMETERS',[2e-4,4e-4])
        sed_cas.set('CLASSES TYPE OF SEDIMENT',['NCO','NCO'])
        sed_cas.set('CLASSES SEDIMENT DENSITY',[2650.,2650.])
        sed_cas.set('CLASSES INITIAL FRACTION',[0.4,0.6])
        sed_cas.write('gai_tmp.cas')
        cas.set('GAIA STEERING FILE','gai_tmp.cas')

        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_flume_bc_bbfmulti.cas',
                       cas=cas)

        # Bedload boundary file + multiclass parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_flume_bc_bbfmulti_par.cas',
                       cas=cas)

        # Bedload boundary file + multiclass + co and nco scalar
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        sed_cas = TelemacCas('gai_flume_bc.cas', get_dico('gaia'))
        sed_cas.set('CLASSES SEDIMENT DIAMETERS',[6e-5,2e-4,4e-4])
        sed_cas.set('CLASSES TYPE OF SEDIMENT',['CO','NCO','NCO'])
        sed_cas.set('CLASSES SEDIMENT DENSITY',[2650.,2650.,2650.])
        sed_cas.set('CLASSES INITIAL FRACTION',[0.2,0.3,0.5])
        sed_cas.set('PRESCRIBED SUSPENDED SEDIMENTS CONCENTRATION VALUES',[0.,0.])
        sed_cas.set('LAYERS CRITICAL EROSION SHEAR STRESS OF THE MUD',0.)
        sed_cas.set('CLASSES SHIELDS PARAMETERS',[100.,100.,100.])
        sed_cas.write('gai_tmp.cas')
        cas.set('GAIA STEERING FILE','gai_tmp.cas')

        self.add_study('vnv_9',
                       'telemac2d',
                       't2d_flume_bc_coh.cas',
                       cas=cas)

        # Bedload boundary file + multiclass parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_10',
                       'telemac2d',
                       't2d_flume_bc_coh_par.cas',
                       cas=cas)

        # Multi class scalar with set distribution
        cas = TelemacCas('t2d_flume_bc.cas', get_dico('telemac2d'))
        sed_cas = TelemacCas('gai_flume_bc.cas', get_dico('gaia'))
        sed_cas.set('CLASSES SEDIMENT DIAMETERS',[2e-4,4e-4])
        sed_cas.set('CLASSES TYPE OF SEDIMENT',['NCO','NCO'])
        sed_cas.set('CLASSES SEDIMENT DENSITY',[2650.,2650.])
        sed_cas.set('CLASSES INITIAL FRACTION',[0.4,0.6])
        sed_cas.set('CLASSES IMPOSED SOLID DISCHARGES DISTRIBUTION',[0.6,0.4])
        sed_cas.write('gai_tmp.cas')
        cas.set('GAIA STEERING FILE','gai_tmp.cas')

        self.add_study('vnv_11',
                       'telemac2d',
                       't2d_flume_bc_multi_dist.cas',
                       cas=cas)

        # Multi class with set distribution parallel
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_12',
                       'telemac2d',
                       't2d_flume_bc_multi_dist_par.cas',
                       cas=cas)
        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """
        # Comparison with reference file
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_flume_bc.slf',
                            eps=[1.E-7])

        # Comparison seq/par.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-7])

        # Comparison with reference file
        self.check_epsilons('vnv_1:GAIRES',
                            'gai_flume_bc.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_1:GAIRES',
                            'vnv_2:GAIRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_flume_bc_multi.slf',
                            eps=[1.E-6])

        # Comparison seq/par.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[5.E-7])

        # Comparison with reference file
        self.check_epsilons('vnv_3:GAIRES',
                            'gai_flume_bc_multi.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_3:GAIRES',
                            'vnv_4:GAIRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_5:T2DRES',
                            'f2d_flume_bc_bbf.slf',
                            eps=[1.E-7])

        # Comparison seq/par.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[1.E-7])

        # Comparison with reference file
        self.check_epsilons('vnv_5:GAIRES',
                            'gai_flume_bc_bbf.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_5:GAIRES',
                            'vnv_6:GAIRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_7:T2DRES',
                            'f2d_bc_bbfmulti.slf',
                            eps=[1.E-7])

        # Comparison seq/par.
        self.check_epsilons('vnv_7:T2DRES',
                            'vnv_8:T2DRES',
                            eps=[1.E-7])

        # Comparison with reference file
        self.check_epsilons('vnv_7:GAIRES',
                            'gai_bc_bbfmulti.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_7:GAIRES',
                            'vnv_8:GAIRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_9:T2DRES',
                            'f2d_flume_bc_coh.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_9:T2DRES',
                            'vnv_10:T2DRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_9:GAIRES',
                            'gai_flume_bc_coh.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_9:GAIRES',
                            'vnv_10:GAIRES',
                            eps=[1.E-8])

        # Comparison with reference file
        self.check_epsilons('vnv_11:T2DRES',
                            'f2d_flume_bc_multi_dist.slf',
                            eps=[1.E-7])

        # Comparison seq/par.
        self.check_epsilons('vnv_11:T2DRES',
                            'vnv_12:T2DRES',
                            eps=[1.E-7])

        # Comparison with reference file
        self.check_epsilons('vnv_11:GAIRES',
                            'gai_flume_bc_multi_dist.slf',
                            eps=[1.E-8])

        # Comparison seq/par.
        self.check_epsilons('vnv_11:GAIRES',
                            'vnv_12:GAIRES',
                            eps=[1.E-8])

    def _post(self):
        """
        Post-treatment processes
        """

        from postel.plot_vnv import vnv_plot1d_polylines
        from data_manip.extraction.telemac_file import TelemacFile

        vnv1 = self.get_study_file('vnv_5:T2DRES')
        res = TelemacFile(vnv1)

        vnv_plot1d_polylines(\
                'BOTTOM',
                res,
                '',
                fig_size=(8, 2),
                record=-1,
                fig_name='img/bottom',
                plot_bottom=True)



