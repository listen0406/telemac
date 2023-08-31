import os, sys
import numpy as np

from data_manip.extraction.telemac_file import TelemacFile
from os import environ, path
import matplotlib.pyplot as plt
from postel.plot1d import plot1d


from postel.plot2d import *
fichier="/home/h99282/telemac/telemac-rom/examples/telemac2d/rom_dev_bump/Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_21_galerkin.npz"
fichier1="/home/h99282/telemac/telemac-rom/examples/telemac2d/rom_dev_bump/Resultats/t2d_bump_FE_X_save.npz"
fichier2="/home/h99282/telemac/telemac-rom/examples/telemac2d/rom_dev_bump/Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_21_galerkin.npz"
fichier3="/home/h99282/telemac/telemac-rom/examples/telemac2d/rom_dev_bump/Resultats/t2d_bump_FE_X_save_h_pod_nb_modes_1_galerkin.npz"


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

H2=np.load(fichier2)
H3=H2["X_save"]
H4=np.load(fichier3)
H5=H4["X_save"]
print(H-H_hf)
res.add_variable('HAUTEUR','')
res.add_data_value('HAUTEUR',0,H)

HH = res.get_data_value('HAUTEUR')
print(HH)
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

poly_points = [[0.0,1.0], [12.0,1.0], [15.0,1.0], [20.0,1.0]]

# List of number of discretized points for each polyline segment
poly_number =[10, 50, 10]

# Getting water depth values over time for each discretized points of the polyline
poly_coord, abs_curv,values_polylines=res.get_timeseries_on_polyline('HAUTEUR', poly_points, poly_number)
print(values_polylines )
#Initialising figure
fig, ax = plt.subplots(figsize=(10,5))

# plot over the polyline of the initial condition
plot1d(ax, poly_coord,values_polylines[:,0], 
       x_label='y (m)',
       y_label='water depth (m)', 
       plot_label='initial 1d condition')

# Displaying legend
ax.legend()

#Showing figure
plt.show()