"""
Validation script for canal
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
import numpy as np
from matplotlib.ticker import MultipleLocator
from matplotlib.colors import LinearSegmentedColormap
from postel.plot2d import plot2d_scalar_filled_contour, plot2d_streamlines
from mpl_toolkits.axes_grid1.inset_locator import inset_axes
import matplotlib.pyplot as plt


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general DATA
        """
        self.rank = 2
        self.tags = ['telemac2d']
        self.pre_pr = True
        self.pre_ph = True
        self.names = []

    def _pre(self):
        """
        Defining the studies
        """

        if self.pre_ph:
            self.names += ['90_e5_PH', '90_e7.5_PH',
                           '90_e10_PH', '90_e15_PH', '60_e5_PH', '60_e7.5_PH',
                           '60_e10_PH', '60_e15_PH', '45_e5_PH', '45_e7.5_PH',
                           '45_e10_PH', '45_e15_PH', '30_e5_PH', '30_e7.5_PH',
                           '30_e10_PH', '30_e15_PH', '30_e5_PH_inv', '30_e5_PH_par'
                           ]

            # canal scalar mode
            self.add_study(self.names[0],
                           'telemac2d',
                           't2d_grids_0_05_90_h30.cas')

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e7_5_PH.txt')
            self.add_study(self.names[1],
                           'telemac2d',
                           't2d_grids_0_05_90_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e10_PH.txt')
            self.add_study(self.names[2],
                           'telemac2d',
                           't2d_grids_0_05_90_e10_PH_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e15_PH.txt')
            self.add_study(self.names[3],
                           'telemac2d',
                           't2d_grids_0_05_90_e15_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e5_PH.slf')
            self.add_study(self.names[4],
                           'telemac2d',
                           't2d_grids_0_05_60_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e7_5_PH.slf')
            self.add_study(self.names[5],
                           'telemac2d',
                           't2d_grids_0_05_60_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e10_PH.slf')
            self.add_study(self.names[6],
                           'telemac2d',
                           't2d_grids_0_05_60_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e15_PH.slf')
            self.add_study(self.names[7],
                           'telemac2d',
                           't2d_grids_0_05_60_e15_PH_h30.cas',
                           cas=cas)

            del cas
            # Angle 45
            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e5_PH.slf')
            self.add_study(self.names[8],
                           'telemac2d',
                           't2d_grids_0_05_45_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e7_5_PH.slf')
            self.add_study(self.names[9],
                           'telemac2d',
                           't2d_grids_0_05_45_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e10_PH.slf')
            self.add_study(self.names[10],
                           'telemac2d',
                           't2d_grids_0_05_45_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e15_PH.slf')
            self.add_study(self.names[11],
                           'telemac2d',
                           't2d_grids_0_05_45_e15_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e5_PH.slf')
            self.add_study(self.names[12],
                           'telemac2d',
                           't2d_grids_0_05_30_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e7_5_PH.slf')
            self.add_study(self.names[13],
                           'telemac2d',
                           't2d_grids_0_05_30_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e10_PH.slf')
            self.add_study(self.names[14],
                           'telemac2d',
                           't2d_grids_0_05_30_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PH.slf')
            self.add_study(self.names[15],
                           'telemac2d',
                           't2d_grids_0_05_30_e15_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_inv_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PH.slf')
            self.add_study(self.names[16],
                           'telemac2d',
                           't2d_grids_0_05_30_e5_PH_h30_inv.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('PARALLEL PROCESSORS', 4)
            cas.set('RESULTS FILE', 'r2d_30_e15_PH_par.slf')
            self.add_study(self.names[17],
                           'telemac2d',
                           't2d_grids_0_05_30_e5_PH_h30_par.cas',
                           cas=cas)

            del cas

        if self.pre_pr:
            ideb_name = len(self.names) - 1
            self.names += ['90_e5_PR', '90_e7.5_PR', '90_e10_PR', '90_e15_PR', '60_e5_PR',
                           '60_e7.5_PR', '60_e10_PR', '60_e15_PR', '45_e5_PR', '45_e7.5_PR',
                           '45_e10_PR', '45_e15_PR', '30_e5_PR', '30_e7.5_PR',
                           '30_e10_PR', '30_e15_PR']

            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e5_PR.txt')
            self.add_study(self.names[ideb_name + 1],
                           'telemac2d',
                           't2d_grids_0_05_90_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e7_5_PR.txt')
            self.add_study(self.names[ideb_name + 2],
                           'telemac2d',
                           't2d_grids_0_05_90_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e10_PR.txt')
            self.add_study(self.names[ideb_name + 3],
                           'telemac2d',
                           't2d_grids_0_05_90_e10_PR_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_grids_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_90_e15_PR.txt')
            self.add_study(self.names[ideb_name + 4],
                           'telemac2d',
                           't2d_grids_0_05_90_e15_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e5_PR.slf')
            self.add_study(self.names[ideb_name + 5],
                           'telemac2d',
                           't2d_grids_0_05_60_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e7_5_PR.slf')
            self.add_study(self.names[ideb_name + 6],
                           'telemac2d',
                           't2d_grids_0_05_60_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e10_PR.slf')
            self.add_study(self.names[ideb_name + 7],
                           'telemac2d',
                           't2d_grids_0_05_60_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_60_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e15_PR.slf')
            self.add_study(self.names[ideb_name + 8],
                           'telemac2d',
                           't2d_grids_0_05_60_e15_PR_h30.cas',
                           cas=cas)

            del cas
            # Angle 45
            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e5_PR.slf')
            self.add_study(self.names[ideb_name + 9],
                           'telemac2d',
                           't2d_grids_0_05_45_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e7_5_PR.slf')
            self.add_study(self.names[ideb_name + 10],
                           'telemac2d',
                           't2d_grids_0_05_45_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e10_PR.slf')
            self.add_study(self.names[ideb_name + 11],
                           'telemac2d',
                           't2d_grids_0_05_45_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_45_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e15_PR.slf')
            self.add_study(self.names[ideb_name + 12],
                           'telemac2d',
                           't2d_grids_0_05_45_e15_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e5_PR.slf')
            self.add_study(self.names[ideb_name + 13],
                           'telemac2d',
                           't2d_grids_0_05_30_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e7_5_PR.slf')
            self.add_study(self.names[ideb_name + 14],
                           'telemac2d',
                           't2d_grids_0_05_30_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e10_PR.slf')
            self.add_study(self.names[ideb_name + 15],
                           'telemac2d',
                           't2d_grids_0_05_30_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_grids_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS DATA FILE', 'grid_file_30_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PR.slf')
            self.add_study(self.names[ideb_name + 16],
                           'telemac2d',
                           't2d_grids_0_05_30_e15_PR_h30.cas',
                           cas=cas)

            del cas

    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('30_e5_PH:T2DRES',
                            'f2d_30_e5_PH.slf',
                            eps=[2.e-6])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('30_e5_PH_par:T2DRES',
                            'f2d_30_e5_PH.slf',
                            eps=[2.e-6])

        # Comparison between sequential and parallel run.
        self.check_epsilons('30_e5_PH:T2DRES',
                            '30_e5_PH_par:T2DRES',
                            eps=[2.e-6])


    def _post(self):
        """
        Post-treatment processes
        """
        # Getting files
        # Coefficient ksi calculé avec la perte de charge
        coeffs = {}
        # Coefficient ksi appliqué dans telemac
        coeffs_applique = {}
        # Hauteurs amont aval
        hauteurs = {}
        # Vitesses amont aval
        vitesses = {}
        # Charges amont aval
        charges = {}

        names_to_plot = [self.names[0]] + self.names[:]
        ligne_amont = [[3.9, 0], [3.9, 0.6]]
        ligne_aval = [[7.5, 0], [7.5, 0.6]]
        num_ligne = [20]

        colors = {5: 'blue',
                  7.5: 'red',
                  10: 'green',
                  15: 'purple'}

        markers = {5: 'D',
                   7.5: 'D',
                   10: 'D',
                   15: 'D'}

        label = {'PH-e5': True,
                 'PH-e7.5': True,
                 'PH-e10': True,
                 'PH-e15': True,
                 'PR-e5': True,
                 'PR-e7.5': True,
                 'PR-e10': True,
                 'PR-e15': True}

        labels_2 = {'PH-e5': ['T2D-result, e=5mm', 'Formula calculation, e=5mm'],
                    'PH-e7.5': ['T2D-result, e=7.5mm', 'Formula calculation, e=7.5mm'],
                    'PH-e10': ['T2D-result, e=10mm', 'Formula calculation, e=10mm'],
                    'PH-e15': ['T2D-result, e=15mm', 'Formula calculation, e=15mm'],
                    'PR-e5': ['T2D-result, e=5mm', 'Formula calculation, e=5mm'],
                    'PR-e7.5': ['T2D-result, e=7.5mm', 'Formula calculation, e=7.5mm'],
                    'PR-e10': ['T2D-result, e=10mm', 'Formula calculation, e=10mm'],
                    'PR-e15': ['T2D-result, e=15mm', 'Formula calculation, e=15mm']}

        coeffs_biblio = {'PH-e5': [],
                         'PH-e7.5': [],
                         'PH-e10': [],
                         'PH-e15': [],
                         'PR-e5': [],
                         'PR-e7.5': [],
                         'PR-e10': [],
                         'PR-e15': []}

        data_2014 = {}

        # Récupération données mesures 2014
        with open('./data_2014.csv') as f:
            f.readline()
            lignes = f.readlines()
            for lg in lignes:
                lsplit = lg.split('\t')
                ang = lsplit[0]
                spc = lsplit[1]
                key_ph = f'PH-e{spc}-{ang}'
                key_pr = f'PR-e{spc}-{ang}'
                data_2014[key_pr] = float(lsplit[2])
                data_2014[key_ph] = float(lsplit[3])

        fig_ph, ax_ph = plt.subplots(1, 1, figsize=(12, 9))
        fig_pr, ax_pr = plt.subplots(1, 1, figsize=(12, 9))
        axes = [ax_pr, ax_ph]

        # Création des lignes théoriques de perte de charge
        for cle in coeffs_biblio:
            spacing = float(cle.split('e')[-1])
            profile = cle.split('-')[0]
            alpha_biblio = np.arange(30, 95, 5)
            print(alpha_biblio)
            l_bilbio = np.multiply(0.6, 1 / np.sin(np.radians(alpha_biblio)))
            nb_biblio = (l_bilbio - 2 * 0.015 - spacing / 1000) / (spacing / 1000 + 0.005)
            ob_biblio = (nb_biblio * 0.005 + 0.030) / l_bilbio
            o_ent_biblio = (1 - ob_biblio) * (2 * 0.02 / 0.35)
            o_biblio = o_ent_biblio + ob_biblio
            if profile == 'PH':
                k_alpha_biblio = 1 + 2.78 * (((90 - alpha_biblio) / 90) ** 2.35) * \
                                 ((1 - o_biblio) / o_biblio) ** 3
                ksi_bilbio = 1.7 * (o_biblio / (1 - o_biblio)) ** 1.6 * k_alpha_biblio
            else:
                k_alpha_biblio = 1 + 1.69 * (((90 - alpha_biblio) / 90) ** 2.35) * \
                                 ((1 - o_biblio) / o_biblio) ** 3
                ksi_bilbio = 2.89 * (o_biblio / (1 - o_biblio)) ** 1.6 * k_alpha_biblio
            print(ksi_bilbio)

            if profile == 'PH':
                ax_ph.plot(alpha_biblio, ksi_bilbio, '--', color=colors[spacing])
            if profile == 'PR':
                ax_pr.plot(alpha_biblio, ksi_bilbio, '--', color=colors[spacing])

        # Récupération et stockage des données nécessaires
        for name in names_to_plot:
            key = f'{name}:T2DRES'
            vnv_1_t2dres = self.get_study_file(key)
            res = TelemacFile(vnv_1_t2dres)
            h_amont = np.mean(
                res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                         varname='WATER DEPTH',
                                         discretized_number=num_ligne)[2])
            h_aval = np.mean(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                                      varname='WATER DEPTH',
                                                      discretized_number=num_ligne)[2])
            v_amont = np.mean(np.sqrt(
                res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                         varname='VELOCITY U',
                                         discretized_number=num_ligne)[2] ** 2 +

                res.get_data_on_polyline(polyline_points=ligne_amont,
                                         record=-1,
                                         varname='VELOCITY V',
                                         discretized_number=num_ligne)[2] ** 2))
            v_aval = np.mean(np.sqrt(
                res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                         varname='VELOCITY U',
                                         discretized_number=num_ligne)[2] ** 2 +

                res.get_data_on_polyline(polyline_points=ligne_aval,
                                         record=-1,
                                         varname='VELOCITY V',
                                         discretized_number=num_ligne)[2] ** 2))

            charge_amont = h_amont + v_amont ** 2 / (2 * 9.81)
            charge_aval = h_aval + v_aval ** 2 / (2 * 9.81)
            coeffs[name] = (charge_amont - charge_aval) * 2 * 9.81 / v_amont ** 2
            hauteurs[name] = [h_amont, h_aval]
            vitesses[name] = [v_amont, v_aval]
            charges[name] = [charge_amont, charge_aval]
            res.close()

        for name in names_to_plot:
            key = f'{name}:T2DGRO'
            output_grid = self.get_study_file(key)
            with open(output_grid) as f:
                lg = f.readlines()[-1]
                coeffs_applique[name] = round(float(lg.split()[3]), 2)
        print('Coefficient calculés dans TELEMAC :')
        print(coeffs_applique)
        name = self.names[-1]
        key = f'{name}:T2DRES'
        vnv_1_t2dres = self.get_study_file(key)
        res = TelemacFile(vnv_1_t2dres)
        h_amont = np.mean(res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                                   varname='WATER DEPTH',
                                                   discretized_number=num_ligne)[2])
        h_aval = np.mean(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                                  varname='WATER DEPTH',
                                                  discretized_number=num_ligne)[2])
        v_amont = np.mean(np.sqrt(
            res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                     varname='VELOCITY U',
                                     discretized_number=num_ligne)[2] ** 2 +

            res.get_data_on_polyline(polyline_points=ligne_amont,
                                     record=-1,
                                     varname='VELOCITY V',
                                     discretized_number=num_ligne)[2] ** 2))
        v_aval = np.mean(np.sqrt(
            res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                     varname='VELOCITY U',
                                     discretized_number=num_ligne)[2] ** 2 +
            res.get_data_on_polyline(polyline_points=ligne_aval,
                                     record=-1,
                                     varname='VELOCITY V',
                                     discretized_number=num_ligne)[2] ** 2))
        charge_amont = h_amont + v_amont ** 2 / (2 * 9.81)
        charge_aval = h_aval + v_aval ** 2 / (2 * 9.81)
        coeffs[name] = (charge_amont - charge_aval) * 2 * 9.81 / v_amont ** 2
        if 'inv' in name:
            coeffs[name] = (charge_aval - charge_amont) * 2 * 9.81 / v_aval ** 2

        print('Perte de charge modèle de base sans grille', charge_amont - charge_aval)
        print('Coeff associé', coeffs[name])

        res.close()
        with open(r'./coeffs.csv', 'w') as f:
            f.write('Config;Coeff appliqué;Coeff post-traité\n')
            for k in coeffs:
                lg = f'{k};{coeffs_applique[k]};{coeffs[k]}\n'
                f.write(lg)
        # Partie création des graphiques
        for name in names_to_plot:
            spacing = float(name.split('_')[1][1:])
            alpha = float(name.split('_')[0])
            profile = name.split('_')[2]
            print(alpha, spacing, name, profile)
            if spacing == 7.5:
                pass
            else:
                spacing = int(spacing)
            key = f'{profile}-e{spacing}'

            print(key)
            if 'inv' not in name:
                if label[key]:
                    if profile == 'PH':
                        ax_ph.plot(alpha, coeffs[name], '.', ms=5, label=labels_2[key][0],
                                   marker=markers[spacing], color=colors[spacing])
                        ax_ph.plot(alpha, coeffs_applique[name], '.', ms=10,
                                   label=labels_2[key][1],
                                   marker='x', color=colors[spacing])
                    else:
                        ax_pr.plot(alpha, coeffs[name], '.', ms=5, label=labels_2[key][0],
                                   marker=markers[spacing], color=colors[spacing])
                        ax_pr.plot(alpha, coeffs_applique[name], '.', ms=10,
                                   label=labels_2[key][1],
                                   marker='x', color=colors[spacing])
                    label[key] = False
                else:
                    if profile == 'PH':
                        ax_ph.plot(alpha, coeffs[name], '.', ms=5,
                                   marker=markers[spacing], color=colors[spacing])
                        ax_ph.plot(alpha, coeffs_applique[name], '.', ms=10,
                                   marker='x', color=colors[spacing])
                    else:
                        ax_pr.plot(alpha, coeffs[name], '.', ms=5,
                                   marker=markers[spacing], color=colors[spacing])
                        ax_pr.plot(alpha, coeffs_applique[name], '.', ms=10,
                                   marker='x', color=colors[spacing])
        for ax in axes:
            ax.legend()
            ax.set_xlim(0., 100.)
            ax.set_xlabel('Angle (°)', fontsize=14)
            ax.set_ylabel('Headloss coefficient', fontsize=14)
            ax.xaxis.set_major_locator(MultipleLocator(10))
            ax.yaxis.set_major_locator(MultipleLocator(0.5))
            ax.yaxis.set_minor_locator(MultipleLocator(0.25))
            ax.grid(which='major')
            ax.grid(which='minor', ls='--')

        fig_name = "img/coeffs.png"
        print(" " * 8 + "~> Plotting " + fig_name)
        fig_ph.tight_layout()
        fig_pr.tight_layout()
        fig_ph.savefig("img/coeffs_PH.png")
        fig_pr.savefig("img/coeffs_PR.png")
        plt.close('all')

        colors = ['#254ca1', '#3155a3', '#4482c3', '#58c2ea', '#6dc2b5', '#71bc79', '#6eb349',
                  '#66b447', '#71b443', '#98c242', '#ced72c', '#f8da01', '#ec9125', '#e1502a',
                  '#e02920', '#e82051', '#e72e86', '#bb4c9b', '#a75a9d', '#c17cb2', '#e5b6d6',
                  '#fefbfd']
        map_vit = LinearSegmentedColormap.from_list('my_colormap', colors, N=256)

        for name in names_to_plot:
            angle = name.split('_')[0]
            grid_poly_file = f'grid_{int(angle)}.txt'
            pol_x = []
            pol_y = []
            with open(grid_poly_file) as f2:
                f2.readline()
                f2.readline()
                f2.readline()
                f2.readline()
                lignes = f2.readlines()
                for lg in lignes:
                    pol_x.append(float(lg.split()[0]))
                    pol_y.append(float(lg.split()[1]))

            key = f'{name}:T2DRES'
            vnv_1_t2dres = self.get_study_file(key)
            res = TelemacFile(vnv_1_t2dres)
            data_u = res.get_data_value('VELOCITY U', -1)
            data_v = res.get_data_value('VELOCITY V', -1)
            if 'inv' in name:
                u_amont = res.get_timeseries_on_points('VELOCITY U', [[6, 0.3]])[0][-1]
                v_amont = res.get_timeseries_on_points('VELOCITY V', [[6, 0.3]])[0][-1]
            else:
                u_amont = res.get_timeseries_on_points('VELOCITY U', [[1, 0.3]])[0][-1]
                v_amont = res.get_timeseries_on_points('VELOCITY V', [[1, 0.3]])[0][-1]
            vnorm_amont = np.sqrt(np.square(u_amont) + np.square(v_amont))
            print('Vitesse à l\'amont', vnorm_amont)
            tri_res = res.tri
            res.close()
            data_vit = np.divide(np.sqrt(np.square(data_u) + np.square(data_v)), vnorm_amont)
            niveaux_vit2 = [0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.2, 1.3,
                            1.4, 1.5, 1.6, 1.7, 1.8, 1.9, 2.]
            fig, ax = plt.subplots(1, 1, figsize=(15, 5))
            img = plot2d_scalar_filled_contour(axe=ax, fig=fig, data=data_vit, mesh=tri_res,
                                               levels=niveaux_vit2,
                                               cmap_name=map_vit, cbar_properties=None,
                                               colorbar=False)
            plot2d_streamlines(axe=ax, mesh=tri_res, fig=fig, data_x=data_u, data_y=data_v,
                               data_name='', color='black')
            ax.set_aspect('equal')
            ax.set_xlim([3.5, 6.2])
            ax.set_ylim([0, 0.6])
            tmp_ax = ax.inset_axes((0., -0.3, 1., 0.2))
            tmp_ax.set_axis_off()
            tmp_ax.tick_params(left=None, labelleft=None, bottom=None, labelbottom=None)
            tmp_ax2 = inset_axes(tmp_ax, '90%', '30%', loc='upper center')
            cbar = fig.colorbar(img, tmp_ax2, fraction=0.01, aspect=30,
                                orientation='horizontal', ticks=niveaux_vit2, extend='both')
            cbar.set_label('Vitesse/V$_{amont}$')
            ax.fill(pol_x, pol_y, facecolor='black',
                    zorder=5, alpha=1., fill=True,
                    linewidth=2.)
            fig.tight_layout()
            fig.savefig(r'img/' + name + '_Velocity_normed.png')
