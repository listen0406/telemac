
"""
Validation script for Garonne
"""
from vvytel.vnv_study import AbstractVnvStudy


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation of Garonne
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['mascaret', 'courlis']
        self.listing = True

    def _pre(self):
        """
        Defining the studies
        """

        # Garonne Canal transcritical kernel
        self.add_study('vnv_1',
                       'mascaret',
                       'hydro_Torr.xcas')

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with reference file
        self.check_epsilons('vnv_1:listing_courlis',
                            'mascaret0_ref.listingcourlis',
                            eps=[0.9],
                            masc=True)
        self.check_epsilons('vnv_1:listing_courlis',
                            'mascaret0_ref.listingcourlis',
                            eps=[1E-2],
                            var1='Cote de l eau',
                            var2='Cote du fond',
                            masc=True)

    def _post(self):
        """
        Post-treatment processes
        """
