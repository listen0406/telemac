"""
Validation script of MascaretCas
Conversion of all Mascaret xcas files
"""
from os import path
from glob import glob
from vvytel.vnv_study import AbstractVnvStudy
from execution.mascaret_cas import MascaretCas

from utils.exceptions import TelemacException

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 0
        self.tags = ['python3', 'mascaret']

    def _pre(self):
        """
        Defining the studies
        """
        from execution.telemac_dico import TelemacDico
        from config import CFGS
        from os import getcwd, sep, mkdir
        import shutil

        current_folder = getcwd()
        vnv_folder = path.join(current_folder, "vnv_mascaret_xcas_cas")
        if path.exists(vnv_folder):
            shutil.rmtree(vnv_folder)
            mkdir(vnv_folder)
        else:
            mkdir(vnv_folder)

        example_mascaret_folder = path.join(
                CFGS.get_root(),
                "examples",
                "mascaret")

        xcas_files = glob(path.join(example_mascaret_folder, "*", "*.xcas"))
        dico_name = path.join(CFGS.get_root(), "sources",
                                  "mascaret", "mascaret.dico")

        ## Translate test case
        for xcas_file in xcas_files:
            print("xcas file  : ", xcas_file)
            case = MascaretCas(
                    xcas_file,
                    dico_name,
                    check_files=False,
                    convert_xcas=True)

            test_case = xcas_file.split('/')[-2] + "_" \
                    + xcas_file.split('/')[-1].split('.')[0]

            folder = vnv_folder + sep + test_case

            if path.exists(folder):
                shutil.rmtree(folder)
                mkdir(folder)
            else:
                mkdir(folder)

            fr_filename = folder + sep + \
                    case.file_name.split(sep)[-1].split('.')[0] + '_fr.cas'
            case.write_case_file(cas_filename=fr_filename, lang='fr')
            print("french case filename : ", fr_filename)
            en_filename = folder + sep + \
                    case.file_name.split(sep)[-1].split('.')[0] + '_en.cas'
            case.write_case_file(cas_filename=en_filename, lang='en')
            print("english case filename : ", en_filename)

    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """
