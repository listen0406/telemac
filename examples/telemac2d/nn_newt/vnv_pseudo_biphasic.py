
"""
Validation script for pseudo-biphasic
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

        # Pseudo biphasique
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_pseudo_biphasic.cas')


        # Pseudo biphasique parallel
        cas = TelemacCas('t2d_pseudo_biphasic.cas', get_dico('telemac2d'))
        cas.write('t2d_pseudo_biphasic.cas')
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_pseudo_biphasic_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with reference file
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_pseudo_biphasique.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-6])

    def _post(self):
        """
        Post-treatment processes
        """
