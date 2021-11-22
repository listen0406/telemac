"""
Validation script for MascaretCas
On three test-cases (Mascaret, Courlis, Tracer) :
    Conversion xcas => cas
    Copyfiles with xcas and cas files
    Execution of the test-cases with cas files
"""
from os import path
from vvytel.vnv_study import AbstractVnvStudy
from execution.mascaret_cas import MascaretCas

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['mascaret', 'python3', 'courlis']

    def _pre(self):
        """
        Defining the studies
        """
        from execution.telemac_dico import TelemacDico
        from config import CFGS
        from os import sep, mkdir, getcwd
        import shutil

        xcas_files = []
        xcas_files.append(path.join(CFGS.get_root(), "examples",
            "courlis", "Garonne", "hydro_Torr.xcas"))
        xcas_files.append(path.join(CFGS.get_root(), "examples",
            "mascaret", "Test23", "mascaret.xcas"))
        xcas_files.append(path.join(CFGS.get_root(), "examples",
            "mascaret", "Test_Tracer", "Cas_5_THERMIC.xcas"))

        dico_name = path.join(CFGS.get_root(), "sources",
                                  "mascaret", "mascaret.dico")

        current_folder = getcwd()

        ## Translate test case
        vnv_folder = path.join(current_folder, "vnv_mascaret_xcas_cas_exe")
        if path.exists(vnv_folder):
            shutil.rmtree(vnv_folder)
            mkdir(vnv_folder)
        else:
            mkdir(vnv_folder)

        for xcas_file in xcas_files:
            case = MascaretCas(
                    xcas_file,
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

            en_filename = folder + sep + \
                    case.file_name.split(sep)[-1].split('.')[0] + '_en.cas'

            case.write_case_file(cas_filename=en_filename, lang='en')

            case.copy_cas_files(folder, verbose=True, copy_cas_file=True)
            print("\n")

            self.add_study('vnv_all_xcas_cas_exe_en_' + test_case,
                           'mascaret',
                           en_filename)

            del(case)

            folder_alter = vnv_folder + sep + test_case + '_alter'

            if path.exists(folder_alter):
                shutil.rmtree(folder_alter)
                mkdir(folder_alter)
            else:
                mkdir(folder_alter)

            case = MascaretCas(
                    en_filename,
                    check_files=False,
                    convert_xcas=True)

            case.copy_cas_files(folder_alter, verbose=True, copy_cas_file=True)
            print("\n")

            en_filename_alter = folder_alter + sep + case.file_name.split(sep)[-1]

            self.add_study('vnv_all_xcas_cas_exe_en_alter_' + test_case,
                           'mascaret',
                           en_filename_alter)

            del(case)


    def _check_results(self):
        """
        Post-treatment processes
        """


    def _post(self):
        """
        Post-treatment processes
        """
