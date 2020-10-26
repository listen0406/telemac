"""
Validation script for turbidity-t3d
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
        self.rank = 5
        self.tags = ['telemac3d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """

        # Turbidity T3D+GAI scalar mode
        self.add_study('vnv_turbidity_scalar',
                       'telemac3d',
                       't3d_turbidity.cas')


        # Turbidity T3D+GAI parallel mode
        cas = TelemacCas('t3d_turbidity.cas', get_dico('telemac3d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_turbidity_para',
                       'telemac3d',
                       't3d_turbidity_par.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_scalar:GAIRES',
#                            'gai_ref_turbidity-t3d.slf',
#                            eps=[1e-3])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_para:GAIRES',
#                            'gai_ref_turbidity-t3d.slf',
#                            eps=[1e-3])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_para:GAIRES',
#                            'vnv_turbidity_scalar:GAIRES',
#                            eps=[1e-3])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_scalar:T3DRES',
#                            'f3d_turbidity-t3d.slf',
#                            eps=[1.])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_para:T3DRES',
#                            'f3d_turbidity-t3d.slf',
#                            eps=[1.])
#
#        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_turbidity_para:T3DRES',
#                            'vnv_turbidity_scalar:T3DRES',
#                            eps=[1.])
    def _post(self):
        """
        Post-treatment processes
        """

