#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
some usefull validation functions for ROM with TELEMAC
"""
import pickle
import scipy.sparse as sp
import numpy as np

##from model_problems.tel_py_routines.coupling_util import build_norms

from elementary_usefull_functions import get_mass_matrix, get_stiff_matrix

def valide_norm(coord_x,coord_y,connect,filin):
    """
    Function to compare the mass and stiffness matrices in coupling_util and in elementary_function
    @input coordx is the x-ccordinate of mesh nodes
    @input coordy is the y-ccordinate of mesh nodes
    @input connect is the connectivity table of the mesh
    """
    npoin = len(coord_x)
    with open(filin, 'rb') as fin:
        x_read = pickle.load(fin)
        x_save_hf = x_read[0:3*npoin, :]
    l2norm_glob, h1norm_glob, xnorm_glob,mass,astiff = \
               build_norms(coord_x, coord_y, connect,x_save_hf, npoin)
    mass_2 = get_mass_matrix(coord_x, coord_y, connect-1)
    print('---> max diff mass',np.max(np.abs(mass_2-mass)))
    stiff_2 = get_stiff_matrix(coord_x, coord_y, connect-1)
    print('---> max diff stiff',np.max(np.abs(stiff_2-astiff)))
    l2norm = sp.block_diag((mass_2,mass_2,mass_2), format='csr')
    h1norm = sp.block_diag((mass_2+stiff_2,mass_2+stiff_2,mass_2+stiff_2), format='csr')
    xnorm = sp.block_diag((stiff_2,stiff_2,stiff_2), format='csr')
    print('---> max diff l2norm ',np.max(np.abs(l2norm-l2norm_glob)))
    print('---> max diff h1norm ',np.max(np.abs(h1norm-h1norm_glob)))
    print('---> max diff xnorm ',np.max(np.abs(xnorm-xnorm_glob)))
