#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Mon May 13 09:27:28 2024

@author: c87683
"""
import matplotlib.pyplot as plt
import numpy as np
import scipy.spatial as sp

from os import environ, path
from mpl_toolkits.mplot3d import Axes3D
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot3d import plot3d_scalar_map
from telapy.api.t3d import Telemac3d

###############################################################################

def loadVtx3D(filename): 
    """
    Permet de charger les sommets d'un maillage 3D d'un fichier .msh (version 2.2)
    conformément au format de GMSH.  
    """
    
    file = open(filename)
    line = file.readline()
    
    while "$Nodes" not in line:
        line = file.readline()
        
    line = file.readline()
    
    nbpoint = int(line)
        
    Vtx = np.zeros((nbpoint,3))
    
    line = file.readline()

    while "$EndNodes" not in line :
        
        line = line.split()
        i = int(line[0])-1
        x = float(line[1])
        y = float(line[2])
        z = float(line[3])
        Vtx[i] = [x,y,z]
        
        line = file.readline()
        
    return Vtx

###############################################################################

# File we are going to use
print("\n-------------------------------------------------\n")
print("ATTENTION, ASSUREZ VOUS QUE VOUS UTILISEZ LES BONS FICHIERs D'ENTRÉS (MAILLAGE, RESULTAT, CAS FILE ET DONNEES TEMPERATURE NODALES")

cas_file_name = path.join(environ['HOMETEL'], 'examples', 'eguzon', 'pure_tracer', 't3d_carre.cas')
res_file_name = path.join(environ['HOMETEL'], 'examples', 'eguzon', 'pure_tracer', 'r3d_carre3.slf')
mesh3d_file_name = path.join(environ['HOMETEL'], 'examples', 'eguzon', 'pure_tracer','mesh','cube3.msh')
filename =path.join(environ['HOMETEL'], 'examples', 'eguzon', 'pure_tracer', 'notebooks','Carre3_tempe.txt')

print(f'fichier utilisés :\n  -> Maillage : {mesh3d_file_name} \n  -> RESULTAT : {res_file_name} \n  -> Cas File {cas_file_name} \n  -> Temperature File {filename}')

# Opening the result file with TelemacFile
res = TelemacFile(res_file_name)

# To see avaible variable:
# res.get_data_var_list()

# Getting tracer 1 value at final time :
data = res.get_data_value('TRACER 1', -1)

# To get x,y,z mesh coordinate:
meshX = res.get_mesh_coord(1)
meshY = res.get_mesh_coord(2)
meshZ = res.get_mesh_coord(3)
vtx_t3d = np.stack((meshX, meshY, meshZ), axis=-1)

# On importe le maillage 3D de Gmsh
vtx_gmsh = loadVtx3D(mesh3d_file_name)

vtx = np.vstack((vtx_gmsh, vtx_t3d))
Tree = sp.KDTree(vtx, copy_data=True)
print("\nArbre construit !")


#distmax = 8.2240782366287388E-002 # carre0
#distmax = 6.9326551810956316E-002 # carre1
#distmax = 6.2391759623085123E-002 # carre2
distmax = 5.0442104316553577E-002 # carre3

# issue de l'option CHECKING THE MESH DE T3D qui nous donne la distance minimale entre 2 noeuds

pairs = Tree.query_pairs(r=distmax/2) # pour le critère de distance on s'appuie sur la valeur du  paramètre lc 

tempe = np.empty(len(pairs),dtype = np.float32)
liste = [i for i in range(len(pairs))]

for i,j in pairs:
    tempe[i] = data[j-len(pairs)]
    liste.remove(i) 

file = open(filename,"w")

for i in range(len(pairs)):
    file.write(f"{tempe[i]}\n")
print("fichier écrit")
