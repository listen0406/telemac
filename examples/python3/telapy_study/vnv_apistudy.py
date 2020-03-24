"""
Validation script for api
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
        self.rank = 0
        self.tags = ['apistudy', 'mascaret', 'telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        
        # Mascaret api run of Test1: run from input files
        # Q in .loi varies from 1837 to 7000
        # Ks in .xcas = 40, 32, 33
        self.add_command('vnv_mascaret',
                         'cd mascaret; python3 test_run.py')

        # Mascaret api run of Test2: run with Ks settings  modified by user
        # Ks in settings = 35, 35, 30
        self.add_command('vnv_mascaret_json',
                         'cd mascaret; python3 test_runchange_ks.py')

        # Mascaret api run of Test3: run with modified settings in python dico
        # Ks in dico is set to 30 in zone  = 2 (3rd zone)
        # Q in dico is set to modified values
        self.add_command('vnv_mascaret_x',
                         'cd mascaret; python3 test_runchange_ks_q.py')

        # Mascaret api run of Test4: run with modified settings in python dico
        # Q perturbed with Gaussian process 
        self.add_command('vnv_mascaret_Gp',
                         'cd mascaret; python3 test_run_gp_sampler.py')

        # Mascaret api run of Test5: Ensemble run with  modified settings in python dico
        # Ks and Q perturbed with sampling in U and BetaMuSigma pdfs in dico
        self.add_command('vnv_mascaret_ens',
                         'cd mascaret; python3 test_ens.py')

        # # Telemac2d api run of Test1: Two runs, the second with  modified settings in python dico
        # # Ks and Q perturbed with values in dico
        # self.add_command('vnv_t2d_run',
        #                  'cd telemac2d; python3 test_run.py')

        # # Telemac2d api run of Test2: Ensemble run with modified settings in python dico
        # # Ks and Q perturbed with sampling in U and BetaMuSigma pdfs in dico
        # self.add_command('vnv_t2d_ens',
        #                  'cd telemac2d; python3 test_ens.py')

        # Telemac2d ensemble utils
        # Ensemble fields
        self.add_command('vnv_ens_fld',
                         'cd telemac2d; python3 test_fld_dict.py')

        # Ensemble observations
        self.add_command('vnv_ens_obs',
                         'cd telemac2d; python3 test_obs_dict.py')

    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
