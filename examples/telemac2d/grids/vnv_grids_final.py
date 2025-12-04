"""
Validation script for canal
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from config import CFGS, update_config
import numpy as np
from matplotlib.ticker import MultipleLocator
import sys
from matplotlib.colors import ListedColormap, LinearSegmentedColormap

sys.path.append(r'C:\Users\guillaume.isserty\Documents\GitHub\utilitaires_hyl')
from Notebooks.Scripts.scripts_plot_2D import *


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d', 'grids']

    def _pre(self):
        """
        Defining the studies
        """
        self.pre_PR = True
        self.pre_PH = True
        self.names = []
        
        if self.pre_PH:
            self.names += ['90_e5_PH', '90_e7.5_PH',
                      '90_e10_PH', '90_e15_PH', '60_e5_PH', '60_e7.5_PH',
                      '60_e10_PH', '60_e15_PH', '45_e5_PH', '45_e7.5_PH',
                      '45_e10_PH', '45_e15_PH', '30_e5_PH', '30_e7.5_PH',
                      '30_e10_PH', '30_e15_PH', '30_e5_PH_inv'
                      ]
                      
            # canal scalar mode
            self.add_study(self.names[0],
                           'telemac2d',
                           't2d_cas_0_05_90_h30.cas')

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e7_5_PH.txt')
            self.add_study(self.names[1],
                           'telemac2d',
                           't2d_cas_0_05_90_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e10_PH.txt')
            self.add_study(self.names[2],
                           'telemac2d',
                           't2d_cas_0_05_90_e10_PH_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e15_PH.txt')
            self.add_study(self.names[3],
                           'telemac2d',
                           't2d_cas_0_05_90_e15_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e5_PH.slf')
            self.add_study(self.names[4],
                           'telemac2d',
                           't2d_cas_0_05_60_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e7_5_PH.slf')
            self.add_study(self.names[5],
                           'telemac2d',
                           't2d_cas_0_05_60_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e10_PH.slf')
            self.add_study(self.names[6],
                           'telemac2d',
                           't2d_cas_0_05_60_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_60_e15_PH.slf')
            self.add_study(self.names[7],
                           'telemac2d',
                           't2d_cas_0_05_60_e15_PH_h30.cas',
                           cas=cas)

            del cas
            # Angle 45
            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e5_PH.slf')
            self.add_study(self.names[8],
                           'telemac2d',
                           't2d_cas_0_05_45_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e7_5_PH.slf')
            self.add_study(self.names[9],
                           'telemac2d',
                           't2d_cas_0_05_45_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e10_PH.slf')
            self.add_study(self.names[10],
                           'telemac2d',
                           't2d_cas_0_05_45_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_45_e15_PH.slf')
            self.add_study(self.names[11],
                           'telemac2d',
                           't2d_cas_0_05_45_e15_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e5_PH.slf')
            self.add_study(self.names[12],
                           'telemac2d',
                           't2d_cas_0_05_30_e5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e7_5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e7_5_PH.slf')
            self.add_study(self.names[13],
                           'telemac2d',
                           't2d_cas_0_05_30_e7_5_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e10_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e10_PH.slf')
            self.add_study(self.names[14],
                           'telemac2d',
                           't2d_cas_0_05_30_e10_PH_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e15_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PH.slf')
            self.add_study(self.names[15],
                           'telemac2d',
                           't2d_cas_0_05_30_e15_PH_h30.cas',
                           cas=cas)

            del cas
            
            cas = TelemacCas('t2d_cas_0_05_30_inv_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e5_PH.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PH.slf')
            self.add_study(self.names[16],
                           'telemac2d',
                           't2d_cas_0_05_30_e5_PH_h30_inv.cas',
                           cas=cas)

            del cas
                      
                      
                      
        if self.pre_PR:
            ideb_name = len(self.names) - 1
            self.names += ['90_e5_PR', '90_e7.5_PR', '90_e10_PR', '90_e15_PR', '60_e5_PR', '60_e7.5_PR',
                          '60_e10_PR', '60_e15_PR', '45_e5_PR', '45_e7.5_PR',
                          '45_e10_PR', '45_e15_PR', '30_e5_PR', '30_e7.5_PR',
                          '30_e10_PR', '30_e15_PR']
        

            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e5_PR.txt')
            self.add_study(self.names[ideb_name+1],
                           'telemac2d',
                           't2d_cas_0_05_90_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e7_5_PR.txt')
            self.add_study(self.names[ideb_name+2],
                           'telemac2d',
                           't2d_cas_0_05_90_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e10_PR.txt')
            self.add_study(self.names[ideb_name+3],
                           'telemac2d',
                           't2d_cas_0_05_90_e10_PR_h30.cas',
                           cas=cas)

            del cas

            # canal parallel mode (automatic creation of cas file)
            cas = TelemacCas('t2d_cas_0_05_90_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_90_e15_PR.txt')
            self.add_study(self.names[ideb_name+4],
                           'telemac2d',
                           't2d_cas_0_05_90_e15_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e5_PR.slf')
            self.add_study(self.names[ideb_name+5],
                           'telemac2d',
                           't2d_cas_0_05_60_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e7_5_PR.slf')
            self.add_study(self.names[ideb_name+6],
                           'telemac2d',
                           't2d_cas_0_05_60_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e10_PR.slf')
            self.add_study(self.names[ideb_name+7],
                           'telemac2d',
                           't2d_cas_0_05_60_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_60_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_60_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_60_e15_PR.slf')
            self.add_study(self.names[ideb_name+8],
                           'telemac2d',
                           't2d_cas_0_05_60_e15_PR_h30.cas',
                           cas=cas)

            del cas
            # Angle 45
            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e5_PR.slf')
            self.add_study(self.names[ideb_name+9],
                           'telemac2d',
                           't2d_cas_0_05_45_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e7_5_PR.slf')
            self.add_study(self.names[ideb_name+10],
                           'telemac2d',
                           't2d_cas_0_05_45_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e10_PR.slf')
            self.add_study(self.names[ideb_name+11],
                           'telemac2d',
                           't2d_cas_0_05_45_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_45_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_45_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_45_e15_PR.slf')
            self.add_study(self.names[ideb_name+12],
                           'telemac2d',
                           't2d_cas_0_05_45_e15_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e5_PR.slf')
            self.add_study(self.names[ideb_name+13],
                           'telemac2d',
                           't2d_cas_0_05_30_e5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e7_5_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e7_5_PR.slf')
            self.add_study(self.names[ideb_name+14],
                           'telemac2d',
                           't2d_cas_0_05_30_e7_5_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e10_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e10_PR.slf')
            self.add_study(self.names[ideb_name+15],
                           'telemac2d',
                           't2d_cas_0_05_30_e10_PR_h30.cas',
                           cas=cas)

            del cas

            cas = TelemacCas('t2d_cas_0_05_30_h30.cas', get_dico('telemac2d'))
            cas.set('GRIDS PARAMETER FILE', 'grid_file_30_e15_PR.txt')
            cas.set('RESULTS FILE', 'r2d_30_e15_PR.slf')
            self.add_study(self.names[ideb_name+16],
                           'telemac2d',
                           't2d_cas_0_05_30_e15_PR_h30.cas',
                           cas=cas)

            del cas
            
            

    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d
        from postel.plot1d import plot1d
        import matplotlib.pyplot as plt
        # Getting files
        # Coefficient ksi calculé avec la perte de charge
        coeffs = {}
        # Coefficient ksi calculé avec la différence de hauteur
        coeffs_avecH = {}
        # Coefficient ksi appliqué dans telemac
        coeffs_applique = {}
        # Hauteurs amont aval
        hauteurs = {}
        # Vitesses amont aval
        vitesses = {}
        # Charges amont aval
        charges = {}
        # Données pour les profils en long
        data_P_long = {'H': {},
                       'Unorm': {},
                       'Charge': {}}

        plot_1D = True
        plot_Plong = False
        plot_2D = False

        names_to_plot = [self.names[0]] + self.names[:]
        ligne_amont = [[3.9, 0], [3.9, 0.6]]
        ligne_aval = [[7.5, 0], [7.5, 0.6]]
        num_ligne = [20]
        pt_amont = [[3.9, 0.3]]
        pt_aval = [[7.5, 0.3]]

        ligne_profil_long = [[0, 0.3], [10, 0.3]]
        num_ligne_profil_long = [100]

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
            for l in lignes:
                lsplit = l.split('\t')
                ang = lsplit[0]
                spc = lsplit[1]
                key_PH = f'PH-e{spc}-{ang}'
                key_PR = f'PR-e{spc}-{ang}'
                data_2014[key_PR] = float(lsplit[2])
                data_2014[key_PH] = float(lsplit[3])
        if plot_Plong:
            figures_Plong = {}
            for k in coeffs_biblio:
                figures_Plong[k] = plt.subplots(3, 1, figsize=(12, 9), sharex=True, gridspec_kw={'hspace': 0})

        if plot_1D:
            fig_PH, ax_PH = plt.subplots(1, 1, figsize=(12, 9))
            fig_PR, ax_PR = plt.subplots(1, 1, figsize=(12, 9))
            fig_profil_long, ax_profil_long = plt.subplots(1, 1, figsize=(12, 9))
            axes = [ax_PR, ax_PH]

            # Création des lignes théoriques de perte de charge
            for cle in coeffs_biblio.keys():
                spacing = float(cle.split('e')[-1])
                profile = cle.split('-')[0]
                alpha_biblio = np.arange(30, 95, 5)
                print(alpha_biblio)
                L_bilbio = np.multiply(0.6, 1 / np.sin(np.radians(alpha_biblio)))
                Nb_biblio = (L_bilbio - 2*0.015 - spacing / 1000) / (spacing / 1000 + 0.005)
                Ob_biblio = (Nb_biblio * 0.005 + 0.030) / L_bilbio
                O_ent_biblio = (1 - Ob_biblio) * (2 * 0.02 / 0.35)
                O_biblio = O_ent_biblio + Ob_biblio
                if profile == 'PH':
                    K_alpha_biblio = 1 + 2.78 * (((90 - alpha_biblio) / 90) ** 2.35) * ((1 - O_biblio) / O_biblio) ** 3
                    ksi_bilbio = 1.7 * (O_biblio / (1 - O_biblio)) ** 1.6 * K_alpha_biblio
                else:
                    K_alpha_biblio = 1 + 1.69 * (((90 - alpha_biblio) / 90) ** 2.35) * ((1 - O_biblio) / O_biblio) ** 3
                    ksi_bilbio = 2.89 * (O_biblio / (1 - O_biblio)) ** 1.6 * K_alpha_biblio
                print(ksi_bilbio)

                if profile == 'PH':
                    ax_PH.plot(alpha_biblio, ksi_bilbio, '--', color=colors[spacing])
                if profile == 'PR':
                    ax_PR.plot(alpha_biblio, ksi_bilbio, '--', color=colors[spacing])

            # Récupération et stockage des données nécessaires
            for iname, name in enumerate(names_to_plot):
                key = f'{name}:T2DRES'
                vnv_1_t2dres = self.get_study_file(key)
                res = TelemacFile(vnv_1_t2dres)
                # print(temp, temp.shape)
                H_amont = np.mean(
                    res.get_data_on_polyline(polyline_points=ligne_amont, record=-1, varname='WATER DEPTH',
                                             discretized_number=num_ligne)[2])
                H_aval = np.mean(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1, varname='WATER DEPTH',
                                                          discretized_number=num_ligne)[2])
                _, abs_curv_long, H_long = res.get_data_on_polyline(polyline_points=ligne_profil_long, record=-1,
                                                                    varname='WATER DEPTH',
                                                                    discretized_number=num_ligne_profil_long)
                V_amont = np.mean(np.sqrt(np.square(
                    res.get_data_on_polyline(polyline_points=ligne_amont, record=-1, varname='VELOCITY U',
                                             discretized_number=num_ligne)[2]) +
                                          np.square(res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                                                             varname='VELOCITY V',
                                                                             discretized_number=num_ligne)[2])))
                V_aval = np.mean(np.sqrt(np.square(
                    res.get_data_on_polyline(polyline_points=ligne_aval, record=-1, varname='VELOCITY U',
                                             discretized_number=num_ligne)[2]) +
                                         np.square(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                                                            varname='VELOCITY V',
                                                                            discretized_number=num_ligne)[2])))
                H_amont_pt = res.get_data_on_points(record=-1, points=pt_amont, varname='WATER DEPTH')[0]
                H_aval_pt = res.get_data_on_points(record=-1,points=pt_aval, varname='WATER DEPTH')[0]
                V_amont_pt = np.sqrt(np.square(res.get_data_on_points(record=-1,points=pt_amont, varname='VELOCITY U')[0]) + np.square(res.get_data_on_points(record=-1,points=pt_amont, varname='VELOCITY U')[0]))
                V_aval_pt = np.sqrt(np.square(res.get_data_on_points(record=-1,points=pt_aval, varname='VELOCITY U')[0]) + np.square(res.get_data_on_points(record=-1,points=pt_aval, varname='VELOCITY U')[0]))

                _, abs_curv_long, U_long = res.get_data_on_polyline(polyline_points=ligne_profil_long, record=-1,
                                                                    varname='VELOCITY U',
                                                                    discretized_number=num_ligne_profil_long)
                _, abs_curv_long, V_long = res.get_data_on_polyline(polyline_points=ligne_profil_long, record=-1,
                                                                    varname='VELOCITY V',
                                                                    discretized_number=num_ligne_profil_long)
                V_norm_long = np.sqrt(np.square(U_long) + np.square(V_long))

                data_P_long['H'][name] = H_long
                data_P_long['Unorm'][name] = V_norm_long
                data_P_long['Charge'][name] = H_long + np.divide(np.square(V_norm_long), 2 * 9.81)

                charge_amont = H_amont + V_amont ** 2 / (2 * 9.81)
                charge_aval = H_aval + V_aval ** 2 / (2 * 9.81)
                coeffs[name] = (charge_amont - charge_aval) * 2 * 9.81 / V_amont ** 2
                coeffs_avecH[name] = (H_amont - H_aval) * 2 * 9.81 / V_amont ** 2
                hauteurs[name] = [H_amont, H_aval]
                vitesses[name] = [V_amont, V_aval]
                charges[name] = [charge_amont, charge_aval]
                res.close()

            for iname, name in enumerate(names_to_plot):
                key = f'{name}:T2DGRO'
                output_grid = self.get_study_file(key)
                with open(output_grid) as f:
                    l = f.readlines()[-1]
                    coeffs_applique[name] = round(float(l.split()[3]), 2)
            print('Coefficient calculés dans TELEMAC :')
            print(coeffs_applique)
            name = self.names[-1]
            key = f'{name}:T2DRES'
            vnv_1_t2dres = self.get_study_file(key)
            res = TelemacFile(vnv_1_t2dres)
            # print(temp, temp.shape)
            H_amont = np.mean(res.get_data_on_polyline(polyline_points=ligne_amont, record=-1, varname='WATER DEPTH',
                                                       discretized_number=num_ligne)[2])
            H_aval = np.mean(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1, varname='WATER DEPTH',
                                                      discretized_number=num_ligne)[2])
            V_amont = np.mean(np.sqrt(np.square(
                res.get_data_on_polyline(polyline_points=ligne_amont, record=-1, varname='VELOCITY U',
                                         discretized_number=num_ligne)[2]) +
                                      np.square(res.get_data_on_polyline(polyline_points=ligne_amont, record=-1,
                                                                         varname='VELOCITY V',
                                                                         discretized_number=num_ligne)[2])))
            V_aval = np.mean(np.sqrt(np.square(
                res.get_data_on_polyline(polyline_points=ligne_aval, record=-1, varname='VELOCITY U',
                                         discretized_number=num_ligne)[2]) +
                                     np.square(res.get_data_on_polyline(polyline_points=ligne_aval, record=-1,
                                                                        varname='VELOCITY V',
                                                                        discretized_number=num_ligne)[2])))
            charge_amont = H_amont + V_amont ** 2 / (2 * 9.81)
            charge_aval = H_aval + V_aval ** 2 / (2 * 9.81)
            coeffs[name] = (charge_amont - charge_aval) * 2 * 9.81 / V_amont ** 2
            if 'inv' in name:
                coeffs[name] = (charge_aval - charge_amont) * 2 * 9.81 / V_aval ** 2

            print('Perte de charge modèle de base sans grille', charge_amont - charge_aval)
            print('Coeff associé', coeffs[name])

            res.close()
            with open(r'./coeffs.csv', 'w') as f:
                f.write('Config;Coeff appliqué;Coeff post-traité\n')
                for k in coeffs:
                    l = f'{k};{coeffs_applique[k]};{coeffs[k]}\n'
                    f.write(l)
            # Partie création des graphiques
            for iname, name in enumerate(names_to_plot):
                spacing = float(name.split('_')[1][1:])
                alpha = float(name.split('_')[0])
                profile = name.split('_')[2]
                print(alpha, spacing, name, profile)
                if spacing == 7.5:
                    pass
                else:
                    spacing = int(spacing)
                key = f'{profile}-e{spacing}'
                key_data = f'{profile}-e{spacing}-{int(alpha)}'

                print(key)
                if plot_Plong:
                    figures_Plong[key][1][0].plot(abs_curv_long, data_P_long['H'][name], label=f'Angle {alpha}')
                    figures_Plong[key][1][1].plot(abs_curv_long, data_P_long['Unorm'][name], label=f'Angle {alpha}')
                    figures_Plong[key][1][2].plot(abs_curv_long, data_P_long['Charge'][name], label=f'Angle {alpha}')
                    plt.rcParams['font.size'] = 15.
                # if not 'inv' in name and not '2N' in name:
                if not 'inv' in name:
                    if label[key]:
                        if profile == 'PH':
                            ax_PH.plot(alpha, coeffs[name], '.', ms=5, label=labels_2[key][0],
                                       marker=markers[spacing], color=colors[spacing])
                            # ax_PH.plot(alpha, data_2014[key_data],'.', ms=10, label='Data', marker='o',
                                       # markeredgecolor=colors[spacing], markerfacecolor='None')
                            ax_PH.plot(alpha, coeffs_applique[name], '.', ms=10,label=labels_2[key][1],
                                       marker='x', color=colors[spacing])
                        else:
                            ax_PR.plot(alpha, coeffs[name], '.', ms=5, label=labels_2[key][0],
                                       marker=markers[spacing], color=colors[spacing])
                            # ax_PR.plot(alpha, data_2014[key_data],'.', ms=10, label='Data', marker='o',
                                       # markeredgecolor=colors[spacing], markerfacecolor='None')
                            ax_PR.plot(alpha, coeffs_applique[name], '.', ms=10, label=labels_2[key][1],
                                       marker='x', color=colors[spacing])
                        label[key] = False
                        # for k in label.keys:
                            # label[k] = False

                    else:
                        if profile == 'PH':
                            ax_PH.plot(alpha, coeffs[name], '.', ms=5,
                                       marker=markers[spacing], color=colors[spacing])
                            # ax_PH.plot(alpha, data_2014[key_data],'.', ms=10, marker='o',
                                       # markeredgecolor=colors[spacing], markerfacecolor='None')
                            ax_PH.plot(alpha, coeffs_applique[name], '.', ms=10,
                                       marker='x', color=colors[spacing])
                        else:
                            ax_PR.plot(alpha, coeffs[name], '.', ms=5,
                                       marker=markers[spacing], color=colors[spacing])
                            # ax_PR.plot(alpha, data_2014[key_data],'.', ms=10, marker='o',
                                       # markeredgecolor=colors[spacing], markerfacecolor='None')
                            ax_PR.plot(alpha, coeffs_applique[name], '.', ms=10,
                                       marker='x', color=colors[spacing])
            for ax in axes:
                ax.legend()
                ax.set_xlim(0., 100.)
                # ax.set_ylim(0., 7.)
                ax.set_xlabel('Angle (°)', fontsize=14)
                ax.set_ylabel('Headloss coefficient', fontsize=14)
                ax.xaxis.set_major_locator(MultipleLocator(10))
                ax.yaxis.set_major_locator(MultipleLocator(0.5))
                ax.yaxis.set_minor_locator(MultipleLocator(0.25))
                ax.grid(which='major')
                ax.grid(which='minor', ls='--')

            fig_name = "img/coeffs.png"
            print(" " * 8 + "~> Plotting " + fig_name)
            fig_PH.tight_layout()
            fig_PR.tight_layout()

            fig_PH.savefig("img/coeffs_PH.png")
            fig_PR.savefig("img/coeffs_PR.png")
            if plot_Plong:
                for key in figures_Plong:
                    figures_Plong[key][1][0].legend()
                    figures_Plong[key][1][0].set_ylabel('Hauteur (m)')
                    figures_Plong[key][1][1].set_ylabel('Vitesse (m/s)')
                    figures_Plong[key][1][2].set_ylabel('Charge (m)')
                    # figures_Plong[key][1][0].set_ylim([0.35, 0.45])
                    # figures_Plong[key][1][1].set_ylim([0.35, 0.75])
                    # figures_Plong[key][1][2].set_ylim([0.35, 0.5])
                    figures_Plong[key][1][0].grid()
                    figures_Plong[key][1][1].grid()
                    figures_Plong[key][1][2].grid()

                    figures_Plong[key][0].savefig(f'img/Plong_{key}.png')



            plt.close('all')

            fig_PH, ax_PH = plt.subplots(1, 1, figsize=(12, 9))
            fig_PR, ax_PR = plt.subplots(1, 1, figsize=(12, 9))
            axes = [ax_PR, ax_PH]
            colors = {5: 'blue',
                      7.5: 'red',
                      10: 'green',
                      15: 'purple'}
            markers = {5: 'D',
                       7.5: 's',
                       10: '^',
                       15: 'o'}
            label = {'PH-e5': True,
                     'PH-e7.5': True,
                     'PH-e10': True,
                     'PH-e15': True,
                     'PR-e5': True,
                     'PR-e7.5': True,
                     'PR-e10': True,
                     'PR-e15': True}

            for iname, name in enumerate(names_to_plot):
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

                if label[key] == True:
                    if profile == 'PH':
                        ax_PH.plot(alpha, coeffs_avecH[name], '.', ms=5, label=key,
                                   marker=markers[spacing], color=colors[spacing])
                    else:
                        ax_PR.plot(alpha, coeffs_avecH[name], '.', ms=5, label=key,
                                   marker=markers[spacing], color=colors[spacing])
                    label[key] = False

                else:
                    if profile == 'PH':
                        ax_PH.plot(alpha, coeffs_avecH[name], '.', ms=5,
                                   marker=markers[spacing], color=colors[spacing])
                    else:
                        ax_PR.plot(alpha, coeffs_avecH[name], '.', ms=5,
                                   marker=markers[spacing], color=colors[spacing])

            for ax in axes:
                ax.legend()
                ax.set_xlim(0., 100.)
                # ax.set_ylim(0., 7.)
                ax.set_xlabel('Angle (°)', fontsize=14)
                ax.set_ylabel('Coefficient de perte de charge', fontsize=14)
                ax.xaxis.set_major_locator(MultipleLocator(10))
                ax.yaxis.set_major_locator(MultipleLocator(0.5))
                ax.yaxis.set_minor_locator(MultipleLocator(0.25))
                ax.grid(which='major')
                ax.grid(which='minor', ls='--')

            fig_name = "img/coeffs_avecH.png"
            print(" " * 8 + "~> Plotting " + fig_name)
            fig_PH.savefig("img/coeffs_PH_avecH.png")
            fig_PR.savefig("img/coeffs_PR_avecH.png")

            plt.close('all')
        if plot_2D:
            colors = ['#254ca1', '#3155a3', '#4482c3', '#58c2ea', '#6dc2b5', '#71bc79', '#6eb349', '#66b447',
                      '#71b443', '#98c242', '#ced72c', '#f8da01', '#ec9125', '#e1502a', '#e02920', '#e82051', '#e72e86',
                      '#bb4c9b', '#a75a9d', '#c17cb2', '#e5b6d6', '#fefbfd']
            Map_Vit = LinearSegmentedColormap.from_list('my_colormap', colors, N=256)

            for iname, name in enumerate(names_to_plot):
                angle = name.split('_')[0]
                grid_poly_file = f'grid_{int(angle)}.txt'
                polX = []
                polY = []
                with open(grid_poly_file) as f2:
                    f2.readline()
                    f2.readline()
                    f2.readline()
                    f2.readline()
                    lignes = f2.readlines()
                    for l in lignes:
                        polX.append(float(l.split()[0]))
                        polY.append(float(l.split()[1]))

                key = f'{name}:T2DRES'
                vnv_1_t2dres = self.get_study_file(key)
                res = TelemacFile(vnv_1_t2dres)
                dataU = res.get_data_value('VELOCITY U', -1)
                dataV = res.get_data_value('VELOCITY V', -1)
                dataH = res.get_data_value('WATER DEPTH', -1)
                if 'inv' in name:
                    U_amont = res.get_timeseries_on_points('VELOCITY U', [[6, 0.3]])[0][-1]
                    V_amont = res.get_timeseries_on_points('VELOCITY V', [[6, 0.3]])[0][-1]
                else:
                    U_amont = res.get_timeseries_on_points('VELOCITY U', [[1, 0.3]])[0][-1]
                    V_amont = res.get_timeseries_on_points('VELOCITY V', [[1, 0.3]])[0][-1]
                Vnorm_amont = np.sqrt(np.square(U_amont) + np.square(V_amont))
                print('Vitesse à l\'amont', Vnorm_amont)
                tri_res = res.tri
                res.close()

                data_vit = np.divide(np.sqrt(np.square(dataU) + np.square(dataV)), Vnorm_amont)
                data_vit_base = np.sqrt(np.square(dataU) + np.square(dataV))
                niveaux_vit = [0.5, 0.55, 0.6, 0.65, 0.7, 0.75, 0.8, 0.85, 0.9, 0.95, 1, 1.25, 1.5]
                niveaux_H = np.round(np.arange(0.3, 0.7, 0.05), 2)
                niveaux_vit_base = np.round(np.arange(0.4, 0.6, 0.02), 2)
                # niveaux_H = niveaux_vit 
                niveaux_vit2 = [0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.2, 1.3, 1.4, 1.5, 1.6, 1.7,
                                1.8, 1.9, 2.]

                rendu = TelemacContourLayout(figsize=(15, 5), tri_res=tri_res)
                rendu.add_contours(data_vit, niveaux_vit2, cmap=Map_Vit, lim_image=[[4.5, 6], [0, 0.6]])
                rendu.add_streamlines(dataU, dataV, dx_grille=0.05, dy_grille=0.05, lim_image=[[4, 6.5], [0, 0.6]],
                                      density=1, linewidth=0.5)
                # rendu.add_cbar_box([0., -0.3, 1., 0.2], 'horizontal', 'upper center', 'Vitesse/V$_{amont}$')
                rendu.ax.fill(polX, polY, facecolor='black',
                             zorder=5, alpha=1., fill=True,
                             linewidth=2.)
                rendu.fig.tight_layout()
                rendu.save_image(r'img/', name + '_Velocity_normed', 'png')

                rendu = TelemacContourLayout(figsize=(15, 7), tri_res=tri_res)
                rendu.add_contours(data_vit_base, niveaux_vit_base, cmap=Map_Vit, lim_image=[[4.5, 6], [0, 0.6]])
                rendu.add_streamlines(dataU, dataV, dx_grille=0.05, dy_grille=0.05, lim_image=[[4.5, 6], [0, 0.6]],
                                      density=1, linewidth=0.5)
                rendu.add_cbar_box([0, -0.7, 1, 0.7], 'horizontal', 'upper center', 'Vitesse/V$_{amont}$')
                rendu.fig.tight_layout()
                rendu.save_image(r'img/', name + '_Velocity_base', 'png')
                #
                # rendu = TelemacContourLayout(figsize=(15, 7), tri_res=tri_res)
                # rendu.add_contours(dataH, niveaux_H, cmap=Map_Vit)
                # rendu.add_streamlines(dataU, dataV, dx_grille=0.05, dy_grille=0.05, lim_image=[[0, 10], [0, 0.6]],
                #                       density=1, linewidth=0.5)
                # rendu.add_cbar_box([0, -0.7, 1, 0.7], 'horizontal', 'upper center', 'Vitesse/V$_{amont}$')
                # rendu.fig.tight_layout()
                # rendu.save_image(r'img/', name + '_Water_Height', 'png')
