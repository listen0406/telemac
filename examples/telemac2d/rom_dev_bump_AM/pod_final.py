#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
ROM script with Telemac
"""

#!/usr/bin/env python3
import os
import sys
import pickle
import numpy as np
from telapy.api.t2d import Telemac2d
from scipy.sparse import csr_matrix
from scipy.sparse.linalg import svds
from mpi4py import MPI
import matplotlib.pyplot as plt
import scipy.sparse as sp
import scipy.sparse.linalg as sp_linalg
import scipy.linalg

#import model_problems.tel_py_routines.coupling_util as coupling_util

from elementary_usefull_functions import get_mass_matrix, get_stiff_matrix
from elementary_usefull_functions import get_boundary_indices
from elementary_usefull_functions import compute_lifted_solution
from elementary_usefull_functions import pod_method
from elementary_usefull_functions import get_elementary_matrix_from_extra_diag_tel_term
from elementary_usefull_functions import assembling, assembling_mat_elem
from elementary_usefull_functions import create_tmp_folder, delete_tmp_folder

from sksparse.cholmod import cholesky

from validation_functions import valide_norm

TMP_DIR_NAME = 'tmp_'

class StudyTelemac2D:
    """
    Classe permettant le lancement du calcul Telemac
    """
    def __init__(self, StudyFiles, case_dir, res_path, tmp_path='/tmp',comm=None):
        
        """
        Fonction d'initialisation pour le calcul TELEMAC-2D
        
        @param studyFiles telemac-2d file names
        @param case_dir directory containing the telemac-2d computation file
        @param res_path is the directory to register the result
        @param tmp_path is a tempory path
        @param comm MPI communicator to parrallelize the computation
        """
        # Fichiers de donnees TELEMAC
        self.CasFile = StudyFiles['t2d.cas']
        self.CliFile = StudyFiles['t2d.cli']
        self.ForFile = StudyFiles['t2d.f']
        self.GeoFile = StudyFiles['t2d.geo']
        self.case_dir = case_dir
        self.tmp_path = tmp_path
        self.res_path = res_path
        # Mpi initialisation
        self.comm = comm
        if self.comm!=None:
            self.rank = self.comm.Get_rank()
            self.ncsize = self.comm.Get_size()
            self.global_num = False
            
        self.X_save = None
        self.t2d = None
        self.erreur_h=None
        self.erreur_u=None
        self.erreur_v=None
        self.erreur_h_l2=None
        self.erreur_u_l2=None
        self.erreur_v_l2=None
        self.erreur_tot=None
        self.root,_ = os.path.splitext(self.CasFile)
        
    def telemac_save_snapshot(self, save=True):
        """
        Function to run the telemac computation and save temporal snapshots
        
        """
        from os import path, sep, chdir, getcwd
        # Creating a temporary folder to run the study
        if self.rank==0:
            tmp_dir, random_string = create_tmp_folder(self.tmp_path, self.case_dir)
            # Moving to the study folder
        else:
            tmp_dir = None
        self.comm.Barrier()
        tmp_dir = self.comm.bcast(tmp_dir, root=0)
        chdir(tmp_dir)
        self.comm.Barrier()    
        # Creation of the instance
        self.t2d = Telemac2d(self.CasFile, user_fortran=self.ForFile, comm=self.comm)
        #self.t2d = Telemac2d(self.CasFile, comm=self.comm)
        # Reading of T3d steering file and run memory allocation
        self.t2d.set_case()
        #
        # Initialisation of the TELEMAC-3D Computation
        self.t2d.init_state_default()
        ntimestep = self.t2d.get('MODEL.NTIMESTEPS')
        npoin = self.t2d.get('MODEL.NPOIN')
        self.X_save = np.zeros((4*npoin, ntimestep))
        X_tmp = np.zeros(4*npoin)

        # time loop
        for i in range(ntimestep):
            print('time step: ', i)         
            self.t2d.run_one_time_step()
            X_tmp[0:npoin] = self.t2d.get_array('MODEL.INCWATERDEPTH')
            X_tmp[npoin:2*npoin] = self.t2d.get_array('MODEL.VELOCITYU')
            X_tmp[2*npoin:3*npoin] = self.t2d.get_array('MODEL.VELOCITYV')
            X_tmp[3*npoin:4*npoin] = self.t2d.get_array('MODEL.WATERDEPTH')
            self.X_save[:, i] = X_tmp
            
        self.comm.Barrier()
        self.t2d.finalize()
        del(self.t2d)
        self.comm.Barrier()
        print('My run is done')

        if save:
            np.savez_compressed(self.res_path+os.sep+self.root+'_X_save.npz',X_save = self.X_save)
        return

    def compute_POD_galerkin(self, nb_pod_modes=None, debug=False, log=True):
        """
        function to compute the POD
        """
        from os import path, sep, chdir, getcwd
        # Creating a temporary folder to run the study
        if self.rank==0:
            tmp_dir, random_string = create_tmp_folder(self.tmp_path, self.case_dir)
        else:
            tmp_dir = None
        self.comm.Barrier()
        # Moving to the study
        tmp_dir = self.comm.bcast(tmp_dir, root=0)
        chdir(tmp_dir)
        self.comm.Barrier()    
        # Creation of the instance
        self.t2d = Telemac2d(self.CasFile, user_fortran=self.ForFile, comm=self.comm)
        # Reading of T3d steering file and run memory allocation
        self.t2d.set_case()
        # Initialisation of the TELEMAC-3D Computation
        self.t2d.init_state_default()
        ntimestep = self.t2d.get('MODEL.NTIMESTEPS')
        # mesh infos
        ikle = self.t2d.get_array('MODEL.IKLE')
        npoin = self.t2d.get('MODEL.NPOIN')
        coord_x = self.t2d.get_array('MODEL.X')
        coord_y = self.t2d.get_array('MODEL.Y')
        # infos on Boundary Conditions
        lihbor = self.t2d.get_array('MODEL.LIHBOR')
        liubor = self.t2d.get_array('MODEL.LIUBOR')
        livbor = self.t2d.get_array('MODEL.LIVBOR')
        nbor = self.t2d.get_array('MODEL.NBOR')
        # boundary indices
        idir_1, idir_2, tmp1, tmp2, tmp3, idir_glob, iint_glob = get_boundary_indices(lihbor, liubor, livbor, nbor, npoin)
         # Registered snapshot recovering
        loaded = np.load(self.res_path+os.sep+self.root+'_X_save.npz',allow_pickle=True) 
        x_read = loaded['X_save']        
        self.x_save_hf = np.zeros((3*npoin, ntimestep))
        self.x_save_hf[0:npoin,:] = x_read[3*npoin:4*npoin, :]# water depth reading
        self.x_save_hf[npoin:3*npoin,:] = x_read[npoin:3*npoin, :]# U,V velocity reading
        increm_h = np.zeros((npoin, ntimestep))
        increm_h = x_read[:npoin, :]
        # norms L2_norm is mass matrix, H1norm_glob is the stiffness matrix, Xnorm_glob is the mass plus the stiffness matrix
        # Les notations de Lei seront a changer
        mass = get_mass_matrix(coord_x, coord_y, ikle-1)
        mass_glob = sp.block_diag((mass,mass,mass), format='csr')
        stiff = get_stiff_matrix(coord_x, coord_y, ikle-1)
        stiff_glob = sp.block_diag((stiff,stiff,stiff), format='csr')
        factor=cholesky(stiff_glob+mass_glob)
        # Calcul de la solution relevee pour la prise en compte des condition de Dirichlet non homogenes
        if log:
            print('lifting function begin')
        shape = np.shape(self.x_save_hf)
        barus = compute_lifted_solution(stiff_glob, iint_glob, idir_glob,self.x_save_hf[idir_glob, :],shape)
        
        if debug:
            print('barus value shape', np.shape(barus))
        x_save_hf_lifted = self.x_save_hf[0:3*npoin, :][:, 0:ntimestep] - barus
        #% use of incremental as snapshots
        x_save_hf_lifted_snapshots = np.zeros(x_save_hf_lifted.shape)
        x_save_hf_lifted_snapshots[:, 1:ntimestep] = np.diff(x_save_hf_lifted, axis=1)
        x0 = x_save_hf_lifted[:, 0]
        if log:
            print('~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~')
            print('==>', np.max(np.abs(self.x_save_hf[:,1]-(x_save_hf_lifted[:,1]+barus[:,1]))))
            print('~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~')
        # Decomposition part : method PCA sklearn or methode basee sur routine Lei
        """
        Initially, the POD was carried out on X_save_hf_lifted_snapshots but the diff
        leads to complicate the second reduced member sm_red since w(n+1) depends of wd0(n)
         w(n+1) = wdir(n+1)+wd0(n+1)
        the POD is done on snapshots wd0(n+1)-wd0(n)
        ==> w(n+1) ~ wdir(n+1)+ ZN*alpha(n+1)+wd0(n)
        """
        #mode_tot, _lambda, Vt = np.linalg.svd(x_save_hf_lifted_snapshots)
        #mode_tot, _lambda = pod_method(x_save_hf_lifted_snapshots, method = 'sklear', norm = mass_glob)
        zn, _lambda, Vt=svds(x_save_hf_lifted_snapshots, nb_pod_modes)
        
##        ZN, _lambda = pod_method(X_save_hf_lifted, n_components = nb_pod_modes, method = 'lei', norm = L2norm_glob)
        if debug:
            print('mode POD information',type(zn), np.shape(zn), type(_lambda), np.shape(_lambda))
            print('lambda info',_lambda[:10])
        # time loop
        x_tmp = np.zeros(4*npoin)
        self.x_save = np.zeros((4*npoin, ntimestep))
##        for i in range(ntimestep):
        L_h=[]
        L_u=[]
        L_v=[]
        L_tot=[]
        for i in range(ntimestep):
            if log:
                print('time step: ', i)
            if i == 0:
                self.t2d.run_one_time_step()
                x_tmp[0:npoin] = self.t2d.get_array('MODEL.INCWATERDEPTH')
                x_tmp[npoin:2*npoin] = self.t2d.get_array('MODEL.VELOCITYU')
                x_tmp[2*npoin:3*npoin] = self.t2d.get_array('MODEL.VELOCITYV')
                x_tmp[3*npoin:4*npoin] = self.t2d.get_array('MODEL.WATERDEPTH')
                self.x_save[:, i] = x_tmp
                if log:
                    lt = self.t2d.get('MODEL.LT')
                    print('LT = ',lt)
            else:
                # run telemac until the construction of the linear system
                # this option is valid for prim linear system without CU preconditionning
                print('Be carreful validity available for :')
                print('1-primitive linear system')
                print('2-No CU preconditionning')
                if log:
                    lt = self.t2d.get('MODEL.LT')
                    print('before get_linear_system LT = ',lt)
                self.t2d.run_one_time_step_to_get_linear_system()
                if log:
                    lt = self.t2d.get('MODEL.LT')
                    print('after get_linear_system LT = ',lt)
                # get boundary info
                hbor = self.t2d.get_array('MODEL.HBOR') # Value of the prescribed depth
                ubor = self.t2d.get_array('MODEL.UBOR') # Value of prescribed horizontal velocity on boundary condition
                vbor = self.t2d.get_array('MODEL.VBOR') # Value of prescribed vertical velocity on boundary conditions
                h = self.t2d.get_array('MODEL.WATERDEPTH')#water depth at previous time step
                hn = self.t2d.get_array('MODEL.WATERDEPTHN')#water depth at previous time step
                u = self.t2d.get_array('MODEL.VELOCITYU')
                if debug:
                    print('diff hn ==> ',np.max(np.abs(self.x_save_hf[0:npoin, i-1]-hn)),np.min(np.abs(self.x_save_hf[0:npoin, i-1]-hn)))
                hbor_n = hn[nbor-1] # hauteur d'eau au pas de temps precedent sur les bords
                # Get Matrix which composed the TELEMAC linear system: AM1, AM2, AM3, BM1, BM2, CM1, CM2             
                am1 = self.get_array_EBE('AM1',ikle)
                am2 = self.get_array_EBE('AM2',ikle)
                am3 = self.get_array_EBE('AM3',ikle)
                bm1 = self.get_array_EBE('BM1',ikle)
                bm2 = self.get_array_EBE('BM2',ikle)
                cm1 = self.get_array_EBE('CM1',ikle)
                cm2 = self.get_array_EBE('CM2',ikle)
                # Get vectors which composed the TELEMAC linear system right hand side: CV1, CV2, CV3
                cv1 = self.t2d.get_array('MODEL.CV1')
                cv2 = self.t2d.get_array('MODEL.CV2')
                cv3 = self.t2d.get_array('MODEL.CV3')
                # Construction of the linear system matrix
                zeros_mat = sp.csr_matrix((npoin, npoin))
                jac = scipy.sparse.bmat([[am1,bm1,bm2],[cm1,am1,zeros_mat],[cm2,zeros_mat,am3]],format='csr')
                sm = np.concatenate([cv1, cv2, cv3])
                # Get the boundary values for h,u,v
                # be carreful for hbor since:
                """
                # Dirichlet condition
                # in propag.F :
                #!
                #!  DIRICHLET BOUNDARY CONDITIONS FOR INCREASE IN H
                #!
                #!  HBOR = HBOR - HN (HBOR ON THE BOUNDARY, HN IN THE DOMAIN)
                """
                xbor_1 = hbor[idir_2] + hn[nbor[idir_2] - 1]
                xbor_2 = ubor[idir_1]
                xbor_3 = vbor[idir_1]
                xbor = np.concatenate((xbor_1,xbor_2,xbor_3))
                
                ###clipping of very small value to avoid pb
                xbor = np.where(np.abs(xbor)<1.e-6,0,xbor)
                # computation of lifted solution
                """
                a local barus can be computed :
                   - barus_local = compute_lifted_solution(Xnorm_glob, Iint_glob, Idir_glob,xBOR,np.shape(np.zeros(3*npoin)))
                or take it directly from barus
                   - barus_local = barus[:,i]
                """
               
                barus_local = np.zeros(3*npoin)
                barus_local[iint_glob] = sp_linalg.spsolve(stiff_glob[iint_glob, :][:, iint_glob], -stiff_glob[iint_glob, :][:, idir_glob].dot(xbor))
                barus_local[idir_glob] = xbor
                #barus_local = compute_lifted_solution(stiff_glob, iint_glob, idir_glob,xbor,np.shape(np.zeros(3*npoin)))
                ##barus_local = barus[:,i]
                if log:
                    print('~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~')
                    print('==>', np.max(np.abs(barus_local-barus[:,i])))
                    print('==> verfication from lifted sol',np.max(np.abs(self.x_save_hf[:,i]-(x_save_hf_lifted[:,i]+barus_local))))
                    print('~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~')
                    
                    # Galerkin method
                    lt = self.t2d.get('MODEL.LT')
                    print('before Galerkin method LT = ',lt)
                    print('=========================')
                    print('=======Begining of=======')
                    print('=====method Galerkin=====')
                    print('=========================')
                """
                in this part the solution considered is 
                    w(n+1) = wdir(n+1)+wd0(n+1)
                the POD is done on snapshots wd0(n+1)-wd0(n) ==> wd0(n+1)~ZN*alpha(n+1)+wd0(n)
                Therefore the estimation of alpha(n+1) is given by:
                  - ZN.T*r(w(n+1))=0
                  - ZN.T*(A*(wdir(n+1)+ZN*alpha(n+1)+wd0(n))-b)=0
                  ==> ZN.T*A*ZN*alpha(n+1)=ZN.T*(b-A*(wdir(n+1)+wd0(n)))
                be carreful w(n+1) is H,U,V but the telemac linear system is for deltaH,U,V
                ==> (deltaH) = (H) - (HN)
                    (   U  ) = (U) - (0 )
                    (   V  ) = (V) - (0 )
                """
                # term xn = (Hn, 0, 0)
                
                print('begin test space')
                right = jac.dot(zn)
                YJ = factor(right)
                # imposer à 0 pour les noeuds Dirichlet
                YJ[idir_glob, :] = 0.
                print('end test space', np.sum(YJ[idir_glob, :].flatten('F')))
                    
                Jac_red = YJ.T.dot(right)
                                    
                xn= np.zeros(3*npoin)
                xn[0:npoin] = hn
                sm_red = YJ.T.dot(-jac.dot(barus_local + x0 - xn) + sm)
                    
                alpha = np.linalg.solve(Jac_red, sm_red)
                x = zn.dot(alpha) + barus_local + x0
                     
                ###clipping of wery small value to avoid pb
                x = np.where(np.abs(x)<1.e-6,0,x)
                if log:
                    print('---------------------------------------------')
                    print('---------- after get_linear_system -----------')
                    print('---------------------------------------------')
                    print('dirichlet X => ',x[idir_glob])
                    print('dirichlet xBOR => ',xbor)
                
                    print('dirichlet X_save_hf => ',self.x_save_hf[idir_glob, i])
                    print('---------------------------------------------')
                self.t2d.set_array('MODEL.WATERDEPTH', x[0:npoin])
                self.t2d.set_array('MODEL.VELOCITYU', x[npoin:2*npoin])
                self.t2d.set_array('MODEL.VELOCITYV', x[2*npoin:3*npoin])
                dh = x[0:npoin] - h
                self.t2d.set_array('MODEL.INCWATERDEPTH', dh)

                if log:
                    print('=========================')
                    print('==========End of=========')
                    print('=====method Galerkin=====')
                    print('=========================')
                
                    lt = self.t2d.get('MODEL.LT')
                    print('after Galerkin method LT = ',lt)
                
###                self.t2d.run_one_time_step_after_solving_linear_system()

                if log:
                    lt = self.t2d.get('MODEL.LT')
                    print('after_solving_linear_system LT = ',lt)

                x_tmp[0:npoin] = self.t2d.get_array('MODEL.INCWATERDEPTH')
                x_tmp[npoin:2*npoin] = self.t2d.get_array('MODEL.VELOCITYU')
                x_tmp[2*npoin:3*npoin] = self.t2d.get_array('MODEL.VELOCITYV')
                x_tmp[3*npoin:4*npoin] = self.t2d.get_array('MODEL.WATERDEPTH')
                self.x_save[:, i] = x_tmp

                if log:
                    print('========comparison===== after_solving_linear_system LT ==')
                    print('diff h ==> ',np.max(np.abs(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin])),np.min(np.abs(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin])))
                    print('diff u ==> ',np.max(np.abs(self.x_save_hf[npoin:2*npoin, i]-x_tmp[npoin:2*npoin])),np.min(np.abs(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin])))
                    print('diff v ==> ',np.max(np.abs(self.x_save_hf[2*npoin:3*npoin, i]-x_tmp[2*npoin:3*npoin])),np.min(np.abs(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin])))
                    print("nmodes",nb_pod_modes)
                    print("ee",np.linalg.norm(np.abs(self.x_save_hf[0:npoin, i]-x[0:npoin]))/np.linalg.norm(np.abs(self.x_save_hf[0:npoin, i])))

                    self.erreur_h=np.max(np.abs(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin]))
                    self.erreur_u=np.max(np.abs(self.x_save_hf[npoin:2*npoin, i]-x_tmp[npoin:2*npoin]))
                    self.erreur_v=np.max(np.abs(self.x_save_hf[2*npoin:3*npoin, i]-x_tmp[2*npoin:3*npoin]))
                    L_h.append(np.linalg.norm(np.abs(self.x_save_hf[0:npoin, i]-x[0:npoin]))/np.linalg.norm(np.abs(self.x_save_hf[0:npoin, i])))
                    L_u.append(np.linalg.norm(np.abs(self.x_save_hf[npoin:2*npoin, i]-x_tmp[npoin:2*npoin]))/np.linalg.norm(np.abs(self.x_save_hf[npoin:2*npoin, i])))
                    L_v.append(np.linalg.norm(np.abs(self.x_save_hf[2*npoin:3*npoin, i]-x_tmp[2*npoin:3*npoin]))/np.linalg.norm(np.abs(self.x_save_hf[2*npoin:3*npoin, i])))
                    L_tot.append(np.linalg.norm(self.x_save_hf[0:npoin, i]-x_tmp[3*npoin:4*npoin]+self.x_save_hf[npoin:2*npoin, i]-x_tmp[npoin:2*npoin])/np.linalg.norm(self.x_save_hf[0:npoin, i]+self.x_save_hf[npoin:2*npoin, i]+self.x_save_hf[2*npoin:3*npoin, i]))
                    print('diff dh ==> ',np.max(np.abs(increm_h[0:npoin, i]-x_tmp[0:npoin])),np.min(np.abs(increm_h[0:npoin, i]-x_tmp[0:npoin]+self.x_save_hf[2*npoin:3*npoin, i]-x_tmp[2*npoin:3*npoin])))
                    LT = self.t2d.get('MODEL.LT')
                    print('At the end of loop LT = ',LT)

                    print('---------------------------------------------')
                    print('--------after solving_linear_system ---------')
                    print('---------------------------------------------')
                    print('dirichlet X => ',x[idir_glob])
                    print('dirichlet xBOR => ',xbor)
                
                    print('dirichlet X_save_hf => ',self.x_save_hf[idir_glob, i])
                    print('---------------------------------------------')
                if i == ntimestep-1:
                  
                
                        name = 'nb_modes_'+str(nb_pod_modes)
                        np.savez_compressed(self.res_path+os.sep+self.root+'_X_save_h_pod_'+name+'_galerkin.npz',X_save = x_tmp[3*npoin:4*npoin])
                        np.savez_compressed(self.res_path+os.sep+self.root+'_X_save_h_pod_'+name+'vitesse_x_galerkin.npz',X_save = x_tmp[npoin:2*npoin])
                        np.savez_compressed(self.res_path+os.sep+self.root+'_X_save_h_pod_'+name+'vitesse_y_galerkin.npz',X_save = x_tmp[2*npoin:3*npoin])

        self.erreur_h_l2=L_h
        self.erreur_u_l2=L_u
        self.erreur_v_l2=L_v   
        self.erreur_tot=L_tot         
        self.comm.Barrier()
        self.t2d.finalize()
        del(self.t2d)
        self.comm.Barrier()
        print('My run is done')                
        return    
        
    def get_array_EBE(self, name, connect):
        """
        Get assembled matrix (Element-By-Element version), given matrix name
        @param name is the name of the matrix to assemble
        @param mat is the global matrix assembled
        """
        full_name = 'MODEL.'+name
        
        mat_d_telemac = self.t2d.get_array(full_name+'D')
        mat_x_telemac = self.t2d.get_array(full_name+'X')
        mat_un_x = get_elementary_matrix_from_extra_diag_tel_term(mat_x_telemac)
        mat_x_glob = assembling_mat_elem(mat_un_x, connect)
        mat_d_glob = sp.diags(mat_d_telemac)
        mat = mat_x_glob + mat_d_glob
        return mat


if __name__ == "__main__":
    from os import path, sep, chdir, getcwd
    
    StudyFiles = {'t2d.f'  :'user_fortran',\
                  't2d.cas':'t2d_bump_FE.cas',\
                  't2d.geo':'geo_bump.slf',\
                  't2d.cli':'geo_bump_flu.cli'}
    
    comm = MPI.COMM_WORLD
    case_dir = getcwd()
    res_path = getcwd()+sep+'Resultats'
    tmp_path='/tmp'
    etude = StudyTelemac2D(StudyFiles,case_dir, res_path,tmp_path=tmp_path,comm=comm)
    etude.telemac_save_snapshot()
    ntimestep = 200
    ERREUR_h=[]
    ERREUR_v=[]
    ERREUR_u=[]
    ERREUR_h_l2=[]
    ERREUR_v_l2=[]
    ERREUR_u_l2=[]
    ERREUR_TOT=[]
    NPOIN=[]
    for i in range(1,200,10):
        print("nombres modes",i)
        etude.compute_POD_galerkin(nb_pod_modes=i, debug=True)
        ERREUR_h.append(etude.erreur_h)
        ERREUR_u.append(etude.erreur_u)
        ERREUR_v.append(etude.erreur_v)
        ERREUR_h_l2.append((np.sum(etude.erreur_h_l2)))
        ERREUR_u_l2.append((np.sum(etude.erreur_u_l2)))
        ERREUR_v_l2.append((np.sum(etude.erreur_v_l2)))
        ERREUR_TOT.append(np.sum(etude.erreur_tot))
        NPOIN.append(i)
    print(ERREUR_u_l2   )
    plt.figure(figsize=(10, 6))
    plt.plot(NPOIN, (1/ntimestep)*np.array(ERREUR_h_l2), label='Erreur sur la hauteur (H)', marker='o', linestyle='-', color='blue')
    plt.plot(NPOIN, (1/ntimestep)*np.array(ERREUR_u_l2), label='Erreur sur la vitesse', marker='s', linestyle='-', color='green')
    #plt.plot(NPOIN, (1/ntimestep)*np.array(ERREUR_v_l2), label='Erreur (V)', marker='s', linestyle='-', color='black')

    #plt.plot(NPOIN, (1/ntimestep)*np.array(ERREUR_TOT), label='Erreur ((H,U,V)', marker='^', linestyle='-', color='red')

    # Ajout des flèches et du texte
    arrow_props = dict(arrowstyle='->', connectionstyle='arc3,rad=.3')
    #plt.annotate('Erreur en fonction du pas de temps', xy=(4000, 0.25), xytext=(6000, 0.5), arrowprops=arrow_props, fontsize=12)
    #plt.text(14000, 0.02, 'Fluctuations faibles', fontsize=12)
    #plt.text(1000, 0.8, 'Fluctuations élevées', fontsize=12)

    plt.xlabel('modes', fontsize=12)
    plt.ylabel('Erreur relative de projection ', fontsize=12)
    plt.title('La convergence de la solution du probléme de reproduction', fontsize=14)
    plt.yscale('log')
    plt.legend()
    plt.grid(True)
    
    plt.tight_layout()
    #plt.savefig(res_path+"/imag1.pdf",format='pdf')
    plt.savefig(res_path+"/fig1.pdf",format='pdf')


    #plt.show()
    
    

