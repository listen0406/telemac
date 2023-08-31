import os, sys
import numpy as np

from data_manip.extraction.telemac_file import TelemacFile
from os import environ, path
import matplotlib.pyplot as plt


from postel.plot2d import *
fichier="Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_21_galerkin.npz"
fichier1="Resultats/t2d_bump_FE_X_save.npz"
fichier2="Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_21_galerkin.npz"
fichier3="Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_1_galerkin.npz"


loaded = np.load(fichier1,allow_pickle=True) 
x_read = loaded['X_save']  
npoin=729
H_hf=x_read[3*npoin:4*npoin,200-1]
FMESH="geo_bump.slf"
res = TelemacFile(FMESH, access='rw')

res.read()

#res.add_variable('HAUTEUR', '')
H1=np.load(fichier)
H=H1["X_save"]
res.add_variable('HAUTEUR', H1)
H2=np.load(fichier2)
H3=H2["X_save"]
H4=np.load(fichier3)
H5=H4["X_save"]
print(H-H_hf)
#res.add_data_value('VITESSE',0,vecteurH) # record en temps = 0
#.write()
#fig, ax = plt.subplots(1, 3, figsize=(8, 8))


# Plotting mesh
#plot2d_triangle_mesh(ax[0], res.tri, color='k')
#plot2d_triangle_mesh(ax[1], res.tri, color='k')
#plot2d_triangle_mesh(ax[2], res.tri, color='k')

#plot2d_scalar_map(fig, ax[0], res.tri, H_hf, data_name='water depth (m)',vmax=1.5,nv=16)
#plot2d_scalar_map(fig, ax[1], res.tri, H, data_name='water depth (m) nmodes=1',vmax=1.5,nv=16)
#plot2d_scalar_map(fig, ax[2], res.tri, np.abs(H-H_hf), data_name='diff 1 modes',vmax=0.1,nv=16)
#plt.show()*/
# Plot the 2d triangulation + scalar map + scalar contour
print(np.max(H-H_hf))

fig, axes = plt.subplots(1, 1, figsize=(15, 6))

# First plot:
ax = axes
ax.set_aspect('equal')
plot2d_scalar_map(fig, ax, res.tri, np.abs(H),vmax=np.max(H),vmin=np.min(H))
plt.title("La valeur absolue de l'écart entre la solution haute fidélité et la reconstruction ")
# Second plot:
#ax = axes[1]
#ax.set_aspect('equal')
#plot2d_scalar_map(fig, ax, res.tri, H_hf, data_name='Hauteur haute fidelité à t=4s')
#plt.tight_layout()
#fig1, ax1 = plt.subplots(1, 1, figsize=(15, 13))
#ax1.set_aspect('equal')
#plot2d_scalar_map(fig, ax1, res.tri,np.abs(H_hf-H), data_name='Erreur $\abs{H_{hf}-\Tilde{H}} ')
plt.tight_layout()
# Third plot:
#ax = axes[1, 0]
#ax.set_aspect('equal')
#plot2d_scalar_map(fig, ax, res.tri, H3, data_name='water depth (m) 21 modes')
# Fourth plot:
#ax = axes[1, 1]
#ax.set_aspect('equal')
#plot2d_scalar_map(fig, ax, res.tri,np.abs(H-H_hf), data_name='diff h-f et solution ooo ')
#ax = axes[2, 0]
#ax.set_aspect('equal')
#plot2d_scalar_map(fig, ax, res.tri,np.abs(H3-H_hf), data_name='diff h-f et solution 21 ')

#ax = axes[2, 1]
#ax.set_aspect('equal')
#plot2d_scalar_map(fig, ax, res.tri,np.abs(H5-H_hf), data_name='diff h-f et solution 21 ')


plt.show()
