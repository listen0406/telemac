#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Elementary functions for ROM with TELEMAC
"""
import scipy.sparse as sp
import scipy.sparse.linalg as sp_linalg
import numpy as np
from sklearn.decomposition import PCA
#from Ex_routines import linear_algebra
import sys

def get_mass_matrix(coordx,coordy,connect):
    """
    Function to compute a mass matrix from mesh coordinates and connectivity
    @input coordx is the x-ccordinate of mesh nodes
    @input coordy is the y-ccordinate of mesh nodes
    @input connect is the connectivity table of the mesh
    @output mass_matrix is the mass matrix of size (npoin,npoin)
    """
    npoin = len(coordx)
    mass_matrix = sp.csr_matrix((npoin,npoin))
    for i in range(np.shape(connect)[1]):
        x_1 = coordx[connect[0,i]]
        x_2 = coordx[connect[1,i]]
        x_3 = coordx[connect[2,i]]
        y_1 = coordy[connect[0,i]]
        y_2 = coordy[connect[1,i]]
        y_3 = coordy[connect[2,i]]
        surfac = 0.5 * ((x_2-x_1)*(y_3-y_1)-(x_3-x_1)*(y_2-y_1))
        m_elem = (surfac/12.)*sp.csr_matrix([[2, 1, 1], [1, 2, 1], [1, 1, 2]])
        p_elem = sp.csr_matrix((npoin,3))
        for k in range(3):
            p_elem[connect[k,i],k]=1
        mass_matrix = mass_matrix + p_elem * m_elem * p_elem.T
    return mass_matrix

def get_stiff_matrix(coordx,coordy,connect):
    """
    Function to compute the stiffness matrix from mesh coordinates and connectivity
    @input coordx is the x-ccordinate of mesh nodes
    @input coordy is the y-ccordinate of mesh nodes
    @input connect is the connectivity table of the mesh
    @output stiff_matrix is the stiffness matrix of size (npoin,npoin)
    """
    npoin = len(coordx)
    stiff_matrix = sp.csr_matrix((npoin,npoin))
    for i in range(np.shape(connect)[1]):
        x_1 = coordx[connect[0,i]]
        x_2 = coordx[connect[1,i]]
        x_3 = coordx[connect[2,i]]
        y_1 = coordy[connect[0,i]]
        y_2 = coordy[connect[1,i]]
        y_3 = coordy[connect[2,i]]
        surfac = 0.5 * ((x_2-x_1)*(y_3-y_1)-(x_3-x_1)*(y_2-y_1))
        b_p = (1./(2*surfac))*np.matrix([[y_3-y_1, y_1-y_2], [x_1-x_3, x_2-x_1]])
        gradphi_1 = np.matrix([[-1], [-1]])
        gradphi_2 = np.matrix([[1], [0]])
        gradphi_3 = np.matrix([[0], [1]])
        s11 = surfac*gradphi_1.T*b_p.T*b_p*gradphi_1
        s22 = surfac*gradphi_2.T*b_p.T*b_p*gradphi_2
        s33 = surfac*gradphi_3.T*b_p.T*b_p*gradphi_3
        s12 = surfac*gradphi_1.T*b_p.T*b_p*gradphi_2
        s21 = s12
        s13 = surfac*gradphi_1.T*b_p.T*b_p*gradphi_3
        s31 = s13
        s23 = surfac*gradphi_2.T*b_p.T*b_p*gradphi_3
        s32 = s23
        s_elem = sp.csr_matrix([[s11[0,0], s12[0,0], s13[0,0]], \
                                [s21[0,0], s22[0,0], s23[0,0]], \
                                [s31[0,0], s32[0,0], s33[0,0]]])
        p_elem = sp.csr_matrix((npoin,3))
        for k in range(3):
            p_elem[connect[k,i],k]=1
        stiff_matrix = stiff_matrix + p_elem * s_elem * p_elem.T
    return stiff_matrix

def get_boundary_indices(lihbor, liubor, livbor, nbor, npoin):
    """
    function to get boundary node indices
    @input lihbor is the array lihbor of the Telemac boundary condition file
    @input liubor is the array liubor of the Telemac boundary condition file
    @input livbor is the array livbor of the Telemac boundary condition file
    @input nbor is the array containing the global numbering of boundary nodes
    @input npoin the number of mesh point
    @output idir_1 is local indices of prescribed flow rate
    @output idir_2 is local indices of prescribed depth
    @output idir_h is the global indice where a Dirichlet condition on h is imposed
    @output idir_u is the global indice where a Dirichlet condition on u is imposed
    @output idir_v is the global indice where a Dirichlet condition on v is imposed
    """
    # 455 (open boundary with free depth, prescribed flowrate)
    idir_1 = np.where(np.logical_and(lihbor == 4, \
                                     liubor == 5, \
                                     livbor == 5))[0] #prescribed flow rate
    # 544 (open boundary with prescribed depth, free velocity)
    idir_2 = np.where(np.logical_and(lihbor == 5, \
                                     liubor == 4, \
                                     livbor == 4))[0] #prescribed depth
    idir_h = nbor[idir_2] - 1
    idir_u = (nbor[idir_1] - 1) + npoin  #offset
    idir_v = (nbor[idir_1] - 1) + 2*npoin #offset
    tmp = np.append(idir_h, idir_u)
    idir_glob = np.append(tmp, idir_v)
    itotal = np.arange(0, 3*npoin)
    iint_glob = np.setdiff1d(itotal, idir_glob)
    return idir_1, idir_2, idir_h, idir_u, idir_v, idir_glob, iint_glob

def compute_lifted_solution(stiff_matrix, int_glob, dir_glob, bord_vec, shape):
    """
    Function to compute problem solution such as:
      |Laplacien Wdir = 0
      |Wdir = W_hf(tn+1)
      Weak formulation led to the system :
      |A(in,in)  A(in,dir) |[Wdir_in ]   |0     |
      |                    |[        ] = |      |==> 1.A(in,in)Wdir_in + A(in,dir)Dirich=0
      |   0      I(dir,dir)|[Wdir_dir]   |Dirich|==> 2.Wdir_in=A(in,in)^{-1}A(in,dir)Dirich
     A is the stiffness matrix
    @input stiff_matrix is the stiffness matrix
    @input int_glob is the list of interior node of the computation domain
    @input dir_glob is the list of node to impose Dirichlet condition
    @input bord_vec is the vector of boundary values
    @output is the lifted solution
    """
    lifted_sol = np.zeros(shape)
    if len(shape) == 1:
        print("heeeeeeello",1)
        lifted_sol[int_glob] = sp_linalg.spsolve(stiff_matrix[int_glob, :][:, int_glob],\
                                    - stiff_matrix[int_glob, :][:, dir_glob].dot(bord_vec))
        lifted_sol[dir_glob] = bord_vec
    else:
        print("heeeeeeello",1)
        lifted_sol[int_glob, :] = sp_linalg.spsolve(stiff_matrix[int_glob, :][:, int_glob],\
                                    - stiff_matrix[int_glob, :][:, dir_glob].dot(bord_vec))
        lifted_sol[dir_glob, :] = bord_vec
    return lifted_sol

def pod_method(matrix, n_components = None, method = 'sklearn', norm = None):
    """
    Function to compute eigenvalues and eignevectors of a matrix
    @input matrix is the element to decompose
    @input n_components number of components to keep
    @input method is the choosen approach
    @input norm is a norm considered
    @output eigenvectors are the eigenvectors of the decomposition
    @output eigenvalues are the eigenvalues of the decomposition
    """
    if method is 'sklearn':
        pca = PCA(n_components, whiten = False)
        pca.fit(matrix)
        eigenvalues = pca.explained_variance_
        right_eigenvectors = pca.components_
        eigenvectors = np.matmul(matrix,right_eigenvectors)
    else:
        eigenvectors, eigenvalues = linear_algebra.POD(matrix, min(np.shape(matrix)), norm)
    return eigenvectors, eigenvalues

def get_elementary_matrix_from_extra_diag_tel_term(extra_diag_term):
    """
    Function to translate telemac extra-diagonal entries to element-wise unassembled matrice 
    (the order of xe entries is explained in Hervouet's book, pp.204-205)
    @input extra_diag_term (Xe in Telemac) is a 2D array of dimension (nelem, 3) or (nelem, 6)
    @output elem_mats is elmentary matrix unassembled of dimension  (3,3, nelem)
    """
    nelem = np.shape(extra_diag_term)[1]
    nentry = np.shape(extra_diag_term)[0]
    elem_mats = np.zeros( (3, 3, nelem), dtype=float)
    if nentry == 3:
        # symmetric
        elem_mats[0, 1, :] = extra_diag_term[0,:]
        elem_mats[0, 2, :] = extra_diag_term[1,:]
        elem_mats[1, 2, :] = extra_diag_term[2,:]
        elem_mats[1, 0, :] = extra_diag_term[0,:]
        elem_mats[2, 0, :] = extra_diag_term[1,:]
        elem_mats[2, 1, :] = extra_diag_term[2,:]
    elif nentry == 6:
        # no symmetric
        elem_mats[0, 1, :] = extra_diag_term[0,:]
        elem_mats[0, 2, :] = extra_diag_term[1,:]
        elem_mats[1, 2, :] = extra_diag_term[2,:]
        elem_mats[1, 0, :] = extra_diag_term[3,:]
        elem_mats[2, 0, :] = extra_diag_term[4,:]
        elem_mats[2, 1, :] = extra_diag_term[5,:]
    else:
        print('problem in get_elementary_matrix_from_extra_diag_tel_term')
        sys.exit() 
    return elem_mats

def assembling(mat_elems, connectivity):
    """
    Assembling of element-wise unassembled matrix mat_un based on the connectivity table (3, nelem)
    @input mat_elems element-wise unassembled matrix (3, 3, nelem)
    @input connectivity is the connectivity table (3, nelem)
    @output matrix_ass is the assembled matrix 
    """
    nelem = np.shape(connectivity)[1]
    nlp = np.shape(connectivity)[0] # P1 discretization
    npoin = np.max(connectivity.flatten('F'))
    matrix_ass = sp.csr_matrix((npoin,npoin))
    for i in range(nelem):
        Pelem = sp.csr_matrix((npoin,3))
        for k in range(nlp):
            Pelem[connectivity[k,i]-1,k]=1
        mat_elem = mat_elems[:,:,i]
        matrix_ass = matrix_ass + Pelem * mat_elem * Pelem.T
    return matrix_ass

def assembling_mat_elem(mat_elem, connectivity):
    """
    Assembling of element-wise unassembled matrix mat_un based on the connectivity table (3, nelem)
    @input mat_elem element-wise unassembled matrix (3, 3, nelem)
    @input connectivity is the connectivity table (3, nelem)
    @output matrix_ass is the assembled matrix 
    """
    nelem = np.shape(connectivity)[1]
    nlp = np.shape(connectivity)[0] # P1 discretization
    i_i = np.tile(np.reshape(connectivity, (nlp, 1, nelem), order='F'), [1, nlp, 1])
    j_j = np.tile(np.reshape(connectivity, (1, nlp, nelem), order='F'), [nlp, 1, 1])
    npoin = np.max(connectivity.flatten('F'))
    matrix_ass = sp.csr_matrix((mat_elem.flatten('F'), (i_i.flatten('F')-1, j_j.flatten('F')-1)), shape=(npoin, npoin))
    return matrix_ass

def create_tmp_folder(tmp_path,data_path):
    """
    Creating temporary folder and copying input files folder
    @param tmp_path is the path for tempory folder
    @param data_path is the path where the repository containing files to be copied are
    """
    import string, random
    from os import sep, mkdir, walk
    from shutil import copy, copytree
    #
    liste_char = string.ascii_letters+string.digits
    compteur = 7
    random_string = ""
    for i in range(compteur):
        random_string += liste_char[random.randint(0,len(liste_char)-1)]
    tmp_dir = tmp_path + sep + 'tmp_' + str(random_string)
    mkdir(tmp_dir)

    # Copying all that is in the case dir into temporary folder
    _, subdirs, files = walk(data_path).__next__()
    for fle in files:
        copy(data_path+sep+fle, tmp_dir)
    for subdir in subdirs:
        copytree(data_path+sep+subdir, tmp_dir+sep+subdir)

    return tmp_dir, random_string

def delete_tmp_folder(tmp_path, res_path, random_string, res_file_3d, res_file_2d):
    """
    Removing temporary folder and copying back result file
    @param tmp_path is the path for tempory folder
    @param res_path is the path where the result files must be copied
    @param random_string random id of the parametric computation
    @param res_file_3d is the telemac-3d result file
    @param res_file_2d is the telemac-2d result file
    """
    from os import path
    from shutil import copy, rmtree
    #
    copy(path.join(tmp_path, 'input.txt'),
         path.join(res_path, 'input_'+random_string+'.txt'))
    copy(path.join(tmp_path, 'output.txt'),
         path.join(res_path, 'output_'+random_string+'.txt'))
    root, ext = path.splitext(res_file_3d)
    copy(path.join(tmp_path, res_file_3d),
         path.join(res_path, root+'_'+random_string+ext))
    root, ext = path.splitext(res_file_2d)
    copy(path.join(tmp_path, res_file_2d),
         path.join(res_path, root+'_'+random_string+ext))

    rmtree(tmp_path)
