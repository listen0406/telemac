
"""
Validation script for hippodrome-t3d_floc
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
        self.tags = ['telemac3d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # hippodrome scalar mode T3D+GAI
        self.add_study('vnv_seq',
                       'telemac3d',
                       't3d_3CO_floc.cas')


        # hippodrome parallel mode T3D+GAI
        cas = TelemacCas('t3d_3CO_floc.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_par',
                       'telemac3d',
                       't3d_3CO_floc_par.cas',
                       cas=cas)

        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file for sequential run
        self.check_epsilons('vnv_seq:GAIRES',
                            'gai_ref_3CO_floc.slf',
                            eps=[1.E-6])

        # Comparison with the last time frame of the reference file for parallel run
        self.check_epsilons('vnv_par:GAIRES',
                            'gai_ref_3CO_floc.slf',
                            eps=[1.E-6])

        # Comparison between sequential and parallel run
        self.check_epsilons('vnv_seq:GAIRES',
                            'vnv_par:GAIRES',
                            eps=[1.E-6])

        # Comparison with the last time frame of the reference file for sequential run.
        self.check_epsilons('vnv_seq:T3DRES',
                            'f3d_3CO_floc.slf',
                            eps=[1.E-6])

        # Comparison with the last time frame of the reference file for parallel run
        self.check_epsilons('vnv_par:T3DRES',
                            'f3d_3CO_floc.slf',
                            eps=[1.E-6])

        # Comparison between sequential and parallel run
        self.check_epsilons('vnv_seq:T3DRES',
                            'vnv_par:T3DRES',
                            eps=[1.E-6])

    def _post(self):
        """
        Post-treatment processes
        """
