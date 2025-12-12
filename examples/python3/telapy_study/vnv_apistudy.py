"""
Validation script for api
"""
import sys

from vvytel.vnv_study import AbstractVnvStudy


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 5
        self.tags = ['api', 'python3', 'apistudy', 'api_mascaret', 'mascaret', 'telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        python = sys.executable

        # Mascaret api run of Test1: run from input files
        # Q in .loi varies from 1837 to 7000
        # Ks in .xcas = 40, 32, 33
        self.add_command('mascaret-run',
                         f'cd mascaret && {python} test_run.py',
                         hpc=True)

        # Mascaret api run of Test2: run with Ks settings  modified by user
        # Ks in settings = 35, 35, 30
        self.add_command('mascaret-runchange_ks',
                         f'cd mascaret && {python} test_runchange_ks.py',
                         hpc=True)

        # Mascaret api run of Test3: run with modified settings in python dico
        # Ks in dico is set to 30 in zone  = 2 (3rd zone)
        # Q in dico is set to modified values
        self.add_command('mascaret-run_change_ks_q',
                         f'cd mascaret && {python} test_runchange_ks_q.py',
                         hpc=True)

        # Mascaret api run of Test4: run with modified settings in python dico
        # Q perturbed with Gaussian process
        self.add_command('mascaret-run_gp_sampler.',
                         f'cd mascaret && {python} test_run_gp_sampler.py',
                         hpc=True)

        # Mascaret api run of Test5: Ensemble run with  modified settings in python dico
        # Ks and Q perturbed with sampling in U and BetaMuSigma pdfs in dico
        self.add_command('mascaret-ens',
                         f'cd mascaret && {python} test_ens.py',
                         hpc=True)

        # Telemac2d api run of Test1: Two runs, the second with  modified settings in python dico
        # Ks and Q perturbed with values in dico
        self.add_command('telemac2d-run',
                         f'cd telemac2d && {python} test_run.py 4',
                         hpc=True)

        # Telemac2d api run of Test2: Ensemble run with modified settings in python dico
        # Ks and Q perturbed with sampling in U and BetaMuSigma pdfs in dico
        self.add_command('telemac2d-ens',
                         f'cd telemac2d && {python} test_ens.py 4',
                         hpc=True)

    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
