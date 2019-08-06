
"""
Validation script for tide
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
        self.rank = 1
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # tide scalar mode type
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_tide-jmj_type.cas')


        # tide parallel mode type
        cas = TelemacCas('t2d_tide-jmj_type.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_tide-jmj_type_par.cas',
                       cas=cas)

        del cas


        # tide scalar mode real NEA prior
        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_tide-NEA_prior_real.cas')


        # tide parallel mode real NEA prior
        cas = TelemacCas('t2d_tide-NEA_prior_real.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_tide-NEA_prior_real_par.cas',
                       cas=cas)

        del cas


        # tide scalar mode type NEA prior
        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_tide-NEA_prior_type.cas')


        # tide parallel mode type NEA prior
        cas = TelemacCas('t2d_tide-NEA_prior_type.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_tide-NEA_prior_type_par.cas',
                       cas=cas)

        del cas


        # tide scalar mode real gen
        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_tide-jmj_real_gen.cas')


        # tide scalar mode type gen
        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_tide-jmj_type_gen.cas')



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_tide-jmj_type.slf',
                            eps=[4.E-3, 3.E-3, 3.E-4, 3.E-4, 3.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_2:T2DRES',
                            'f2d_tide-jmj_type.slf',
                            eps=[5.E-3, 3.E-3, 4.E-4, 4.E-4, 2.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[5.E-3, 4.E-3, 4.E-4, 4.E-4, 2.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_tide-NEA_prior_real.slf',
                            eps=[3.E-3, 2.E-3, 2.E-2, 2.E-2, 3.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_4:T2DRES',
                            'f2d_tide-NEA_prior_real.slf',
                            eps=[3.E-3, 2.E-3, 2.E-2, 2.E-2, 3E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[3.E-3, 2.E-3, 2.E-2, 2.E-2, 3.E-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T2DRES',
                            'f2d_tide-NEA_prior_type.slf',
                            eps=[5.E-2, 3.E-2, 3.E-2, 3.E-2, 5.E-2])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_6:T2DRES',
                            'f2d_tide-NEA_prior_type.slf',
                            eps=[6.E-2, 4.E-2, 4.E-2, 4.E-2, 6.E-2])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[6.E-2, 4.E-2, 4.E-2, 4.E-2, 6.E-2])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_7:T2DRES',
                            'f2d_tide-jmj_real_gen.slf',
                            eps=[4.E-4, 5.E-4, 2.E-4, 2.E-4, 6.E-4])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_8:T2DRES',
                            'f2d_tide-jmj_type_gen.slf',
                            eps=[4.E-3, 2.E-3, 3.E-4, 3.E-4, 2.E-3])


    def _post(self):
        """
        Post-treatment processes
        """

