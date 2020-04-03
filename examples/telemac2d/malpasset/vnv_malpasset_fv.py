
"""
Validation script for Malpasset
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of Malpasset
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac2d', 'fv']

    def _pre(self):
        """
        Defining the studies
        """
        #======================================================================
        # ROE run
#        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
#        cas.set('FINITE VOLUME SCHEME', 0)
#        self.add_study('roe_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
#        # ROE parallel mode
#        cas.set('PARALLEL PROCESSORS', 4)
#        self.add_study('roe_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
#        del cas

        #======================================================================
        # KIN1 run
        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        self.add_study('kin1_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
        # KIN1 parallel mode
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('kin1_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
        del cas

        #======================================================================
        # KIN2 run
        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 1)
        cas.set('FINITE VOLUME SCHEME SPACE ORDER', 2)
        self.add_study('kin2_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
        # KIN2 parallel mode
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('kin2_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
        del cas

#        #======================================================================
#        # ZOKAGOA run
#        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
#        cas.set('FINITE VOLUME SCHEME', 3)
#        self.add_study('zoka_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
#        # ZOKAGOA parallel mode
#        cas.set('PARALLEL PROCESSORS', 4)
#        self.add_study('zoka_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
#        del cas

#        #======================================================================
#        # TCHAMEN run
#        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
#        cas.set('FINITE VOLUME SCHEME', 4)
#        self.add_study('tcha_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
#        # TCHAMEN parallel mode
#        cas.set('PARALLEL PROCESSORS', 4)
#        self.add_study('tcha_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
#        del cas

        #======================================================================
        # HLLC run
        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 5)
        self.add_study('hllc_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
        # HLLC parallel mode
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('hllc_par', 'telemac2d', 't2d_malpasset_FV_par.cas', cas=cas)
        del cas

        #======================================================================
        # WAF run
        cas = TelemacCas('t2d_malpasset-hllc.cas', get_dico('telemac2d'))
        cas.set('FINITE VOLUME SCHEME', 6)
        self.add_study('waf_seq', 'telemac2d', 't2d_malpasset_FV.cas', cas=cas)
        del cas

    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """

