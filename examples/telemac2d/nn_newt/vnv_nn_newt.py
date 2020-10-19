
"""
Validation script for non-newtonian model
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
        self.rank = 2
        self.tags = ['fv','telemac2d']
        self.listing = True

    def _pre(self):
        """
        Defining the studies
        """

        # Bingham option 1
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_nn_newt.cas')


        # Bingham option 1 parallel
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_nn_newt_par.cas',
                       cas=cas)


        # Bingham option 2
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('BINGHAM OPTION', 2)

        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_nn_newt_opt2.cas',
                       cas=cas)

        # Bingham option 2 parallel
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('BINGHAM OPTION', 2)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_nn_newt_opt2_par.cas',
                       cas=cas)

        # Bingham option 3
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('BINGHAM OPTION', 3)

        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_nn_newt_opt3.cas',
                       cas=cas)

        # Bingham option 3 parallel
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('BINGHAM OPTION', 3)

        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_nn_newt_opt3_par.cas',
                       cas=cas)

        # Herschel-Bulkley n=1.5
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('NON-NEWTONIAN MODEL', 2)
        cas.set('HERSCHEL-BULKLEY POWER-LAW INDEX', 1.5)

        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_nn_newt_HB.cas',
                       cas=cas)

        # Herschel-Bulkley n=1.5 parallel
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('NON-NEWTONIAN MODEL', 2)
        cas.set('HERSCHEL-BULKLEY POWER-LAW INDEX', 1.5)

        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_nn_newt_HB_par.cas',
                       cas=cas)

        # Herschel-Bulkley n=0.5
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('NON-NEWTONIAN MODEL', 2)
        cas.set('HERSCHEL-BULKLEY POWER-LAW INDEX', 0.5)

        self.add_study('vnv_9',
                       'telemac2d',
                       't2d_nn_newt_HB_05.cas',
                       cas=cas)

        # Herschel-Bulkley n=0.5 parallel
        cas = TelemacCas('t2d_nn_newt.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        cas.set('NON-NEWTONIAN MODEL', 2)
        cas.set('HERSCHEL-BULKLEY POWER-LAW INDEX', 0.5)

        self.add_study('vnv_10',
                       'telemac2d',
                       't2d_nn_newt_HB_05_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with reference file
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_nn_newt.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_nn_newt_opt2.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_5:T2DRES',
                            'f2d_nn_newt_opt3.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_7:T2DRES',
                            'f2d_nn_newt_HB.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_7:T2DRES',
                            'vnv_8:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_9:T2DRES',
                            'f2d_nn_newt_HB_05.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_9:T2DRES',
                            'vnv_10:T2DRES',
                            eps=[1.E-15])

    def _post(self):
        """
        Post-treatment processes
        """
