"""
Validation script for coupling
"""
from os import environ

from vvytel.vnv_study import AbstractVnvStudy


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 0
        self.tags = ['api', 'api_mascaret', 'python3', 'coupling', 'mascaret', 'telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        # Coulpling run of Channel_Manning
        hometel_var = environ['HOMETEL']

        #Simple channel coupling described by a python file
        self.add_command('vnv_coupling_channel_manning',
                         'cd channel_manning ;'
                         'python3 {}/scripts/python3/'
                         'run_cpl.py long'.format(hometel_var),
                         hpc=True)

        #Simple channel with initial discontinuity described by a python file
        self.add_command('vnv_coupling_channel_ic',
                         'cd channel_ic ;'
                         'python3 {}/scripts/python3/'
                         'run_cpl.py long'.format(hometel_var),
                         hpc=True)

        #Simple channel with varying upstream bdry cond described by a python file
        self.add_command('vnv_coupling_channel_bc',
                         'cd channel_bc ;'
                         'python3 {}/scripts/python3/'
                         'run_cpl.py long'.format(hometel_var),
                         hpc=True)

        #Real life coupling driven by a user defined procedure
        self.add_command('vnv_coupling_bayonne',
                         'cd bayonne ;'
                         'python3 ./driven_coupling.py',
                         hpc=True)


    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
