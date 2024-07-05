#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Wed Jul  3 14:01:12 2024

@author: c87683
"""

import numpy as np
import matplotlib.pyplot as plt

# On lit à la main les données du fichier ErrorLvlT3D.txt et ErrorLvlFF.txt

# DONNEES T3D
NbNodesT3D = np.array([10703, 26565, 52080, 100368])
ErrorLvlsT3D = np.array([0.056863, 0.0182312,  0.00985059, 0.00604506])

# DONNEES FREEFEM++
NbNodesFF = np.array([216, 1331, 9261, 29791])
#ErrorLvlsFF = np.array([0.329824, 0.092376,  0.0271695, 0.0148875])    #qforder = 5 (default)
#ErrorLvlsFF = np.array([0.407701, 0.114002,  0.0328171, 0.0174558])    #qforder = 2
#ErrorLvlsFF = np.array([0.321266, 0.0904529,  0.0267632, 0.0147416])   #qforder = 3
ErrorLvlsFF = np.array([0.0594099, 0.0106351,  0.0013524, 0.00046334])  #qfv     = qfV1lump


fig, (ax1,ax2) = plt.subplots(1,2,figsize = (8,5))

# REMARQUE : dans les plots ci-dessous vous remarquerez que l'on multiplie les données par, par exemple,
#            1e-7, car comme on affiche en echelle log-log cela a pour conséquence de seulement translatées
#            les droites, ce qui permet de mieux voir à quelle droite la droite empirique est parrallele.
#            Cela ne modifie en rien l'interpretation des résultats !

ax1.loglog(NbNodesT3D, ErrorLvlsT3D*1e-7, label = '0rdre empirique')
ax1.loglog(NbNodesT3D, 1/NbNodesT3D*1e-4, label ='Ordre 1')
ax1.loglog(NbNodesT3D, 1/NbNodesT3D**2, label ='Ordre 2')
ax1.loglog([NbNodesT3D[0],NbNodesT3D[-1]], np.array([ErrorLvlsT3D[0], ErrorLvlsT3D[-1]])*1e-7, linestyle='dashed')
ax1.legend()
ax1.set_xlabel('Nombre de noeuds')
ax1.set_ylabel("Niveau d'erreur (log scale)")
ax1.set_title('Telemac3D')

ax2.loglog(NbNodesFF, ErrorLvlsFF*1e-8, label = '0rdre empirique')
ax2.loglog(NbNodesFF, 1/NbNodesFF*1e-6, label = 'Ordre 1')
ax2.loglog(NbNodesFF, 1/NbNodesFF**2*1e-4, label ='Ordre 2')
ax2.loglog([NbNodesFF[0], NbNodesFF[-1]], np.array([ErrorLvlsFF[0], ErrorLvlsFF[-1]])*1e-8, linestyle='dashed')
ax2.legend()
ax2.set_xlabel('Nombre de noeuds')
ax2.set_title('FreeFem++')

fig.suptitle('Courbe de convergence en norme  ${L_2}$')

a_T3D = (np.log(ErrorLvlsT3D[-1])-np.log(ErrorLvlsT3D[0]))/(np.log(NbNodesT3D[-1]) - np.log(NbNodesT3D[0]))
a_FF = (np.log(ErrorLvlsFF[-1])-np.log(ErrorLvlsFF[0]))/(np.log(NbNodesFF[-1]) - np.log(NbNodesFF[0]))

ax1.text(NbNodesT3D[0], ErrorLvlsT3D[-1]*5e-8  , 'coef directeur = {:.2f}'.format(a_T3D), c='r', fontsize = 10)
ax2.text(NbNodesFF[0], ErrorLvlsFF[-1]*3e-9  , 'coef directeur = {:.2f}'.format(a_FF), c='r', fontsize = 10)

plt.show()
