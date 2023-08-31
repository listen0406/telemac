#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Solve the TELEMAC-2D system directly in python
"""
import os
import sys
import pickle
import numpy as np
from telapy.api.t2d import Telemac2d
import matplotlib.pyplot as plt
from mpi4py import MPI

import scipy.sparse as sp
import scipy.sparse.linalg as sp_linalg
import scipy.linalg

from elementary_usefull_functions import get_mass_matrix, get_stiff_matrix
from elementary_usefull_functions import get_boundary_indices
from elementary_usefull_functions import compute_lifted_solution
from elementary_usefull_functions import pod_method
from elementary_usefull_functions import get_elementary_matrix_from_extra_diag_tel_term
from elementary_usefull_functions import assembling, assembling_mat_elem
from elementary_usefull_functions import create_tmp_folder, delete_tmp_folder

from sksparse.cholmod import cholesky

from validation_functions import valide_norm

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

    def compute_telemac_system(self,debug=False):
        """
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
        nelem = self.t2d.get('MODEL.NELMAX')
         # mesh infos
        IKLE = self.t2d.get_array('MODEL.IKLE')
        Nhf = self.t2d.get('MODEL.NPOIN')
        coord_x = self.t2d.get_array('MODEL.X')
        coord_y = self.t2d.get_array('MODEL.Y')
        # infos on Boundary Conditions
        LIHBOR = self.t2d.get_array('MODEL.LIHBOR')
        LIUBOR = self.t2d.get_array('MODEL.LIUBOR')
        LIVBOR = self.t2d.get_array('MODEL.LIVBOR')
        NBOR = self.t2d.get_array('MODEL.NBOR')
        # boundary indices
        Idir_1, Idir_2, tmp1, tmp2, tmp3, Idir_glob, Iint_glob = get_boundary_indices(LIHBOR, LIUBOR, LIVBOR, NBOR, Nhf)
         # Registered snapshot recovering
        loaded = np.load(self.res_path+os.sep+self.root+'_X_save.npz',allow_pickle=True) 
        X_read = loaded['X_save']
        self.X_save_hf = np.zeros((3*Nhf, ntimestep))
        self.X_save_hf[0:Nhf,:] = X_read[3*Nhf:4*Nhf, :]# water depth reading
        self.X_save_hf[Nhf:3*Nhf,:] = X_read[Nhf:3*Nhf, :]# U,V velocity reading

        X_tmp = np.zeros(4*Nhf)
        self.X_save = np.zeros((4*Nhf, ntimestep))
        YY=np.zeros((ntimestep-1))
        YYY=np.arange(ntimestep)
        for i in range(ntimestep):
            print('time step: ', i)
            if i == 0 :
                self.t2d.run_one_time_step()
                X_tmp[0:Nhf] = self.t2d.get_array('MODEL.INCWATERDEPTH')
                X_tmp[Nhf:2*Nhf] = self.t2d.get_array('MODEL.VELOCITYU')
                X_tmp[2*Nhf:3*Nhf] = self.t2d.get_array('MODEL.VELOCITYV')
                X_tmp[3*Nhf:4*Nhf] = self.t2d.get_array('MODEL.WATERDEPTH')
                self.X_save[:, i] = X_tmp
                LT = self.t2d.get('MODEL.LT')
                print('LT = ',LT)
            else:
                # run telemac until the construction of the linear system
                # this option is valid for prim linear system without CU preconditionning
                print('Be carreful validity available for :')
                print('1-primitive linear system')
                print('2-No CU preconditionning')
                LT = self.t2d.get('MODEL.LT')
                print('before get_linear_system LT = ',LT)
                self.t2d.run_one_time_step_to_get_linear_system()
                LT = self.t2d.get('MODEL.LT')
                print('after get_linear_system LT = ',LT)
                # get boundary info
                HBOR = self.t2d.get_array('MODEL.HBOR') # Value of the prescribed depth
                UBOR = self.t2d.get_array('MODEL.UBOR') # Value of prescribed horizontal velocity on boundary condition
                VBOR = self.t2d.get_array('MODEL.VBOR') # Value of prescribed vertical velocity on boundary conditions
                HN = self.t2d.get_array('MODEL.WATERDEPTHN') #water depth at previous time step
                H = self.t2d.get_array('MODEL.WATERDEPTH')
                HBOR_N = HN[NBOR-1] # hauteur d'eau au pas de temps precedent sur les bords
                #get linear system element
                # AM1, AM2, AM3, BM1, BM2, CM1, CM2
                cm1 = self.get_array_EBE('CM1',IKLE)
                am1 = self.get_array_EBE('AM1',IKLE)
                am2 = self.get_array_EBE('AM2',IKLE)
                am3 = self.get_array_EBE('AM3',IKLE)
                bm1 = self.get_array_EBE('BM1',IKLE)
                bm2 = self.get_array_EBE('BM2',IKLE)
                cm2 = self.get_array_EBE('CM2',IKLE)
                # right hand side
                cv1 = self.t2d.get_array('MODEL.CV1')
                cv2 = self.t2d.get_array('MODEL.CV2')
                cv3 = self.t2d.get_array('MODEL.CV3')
                # Construction of the linear system matrix
                zeros_mat = sp.csr_matrix((Nhf, Nhf))
                Jac = scipy.sparse.bmat([[am1,bm1,bm2],[cm1,am1,zeros_mat],[cm2,zeros_mat,am3]],format='csr')
                sm = np.concatenate([cv1, cv2, cv3])
                # Dirichlet condition
                # in propag.F :
                #!
                #!  DIRICHLET BOUNDARY CONDITIONS FOR INCREASE IN H
                #!
                #!  HBOR = HBOR - HN (HBOR ON THE BOUNDARY, HN IN THE DOMAIN)
                xBOR_1 = HBOR[Idir_2] + HN[NBOR[Idir_2] - 1]
                xBOR_2 = UBOR[Idir_1]
                xBOR_3 = VBOR[Idir_1]
                xBOR = np.concatenate((xBOR_1,xBOR_2,xBOR_3))
                ###clipping of wery small value to avoid pb
                #xBOR = np.where(np.abs(xBOR)<1.e-14,0,xBOR)                

                Jac_int_int = Jac[Iint_glob, :][:, Iint_glob]
                Jac_int_dir = Jac[Iint_glob, :][:, Idir_glob]
                Jac_int = Jac[Iint_glob, :]
                # !!! be carreful w(n+1) is H,U,V but the telemac linear system is for deltaH,U,V
                # cv1_new = cv1 + AM1*HN
                # cv2_new = cv2 + CM1*HN
                # cv3_new = cv2 + CM2*HN
                cv1_new = cv1 + am1*HN
                cv2_new = cv2 + cm1*HN
                cv3_new = cv3 + cm2*HN
                sm_modif = np.concatenate([cv1_new, cv2_new, cv3_new])
                sm_int = sm_modif[Iint_glob]
                # BC
                sec_men_int = sm_int - Jac_int_dir.dot(xBOR)
                # h-f resolution
                Xint = sp_linalg.spsolve(Jac_int_int, sec_men_int)
                # from internal points to all points                
                X = np.zeros(3*Nhf)
                X[Iint_glob] = Xint
                X[Idir_glob] = xBOR
                
                self.t2d.set_array('MODEL.WATERDEPTH', X[0:Nhf])
                self.t2d.set_array('MODEL.VELOCITYU', X[Nhf:2*Nhf])
                self.t2d.set_array('MODEL.VELOCITYV', X[2*Nhf:3*Nhf])
                dH = X[0:Nhf] - H
                self.t2d.set_array('MODEL.INCWATERDEPTH', dH)
            
                LT = self.t2d.get('MODEL.LT')
                print('The linear system is solved LT = ',LT)

                X_tmp[0:Nhf] = self.t2d.get_array('MODEL.INCWATERDEPTH')
                X_tmp[Nhf:2*Nhf] = self.t2d.get_array('MODEL.VELOCITYU')
                X_tmp[2*Nhf:3*Nhf] = self.t2d.get_array('MODEL.VELOCITYV')
                X_tmp[3*Nhf:4*Nhf] = self.t2d.get_array('MODEL.WATERDEPTH')
                
                self.X_save[:, i] = X_tmp
                print('=============comparison===========')
                print('diff h ==> ',np.max(np.abs(self.X_save_hf[0:Nhf, i]-X_tmp[3*Nhf:4*Nhf])),np.min(np.abs(self.X_save_hf[0:Nhf, i]-X_tmp[3*Nhf:4*Nhf])))
                print('diff u ==> ',np.max(np.abs(self.X_save_hf[Nhf:2*Nhf, i]-X_tmp[Nhf:2*Nhf])),np.min(np.abs(self.X_save_hf[0:Nhf, i]-X_tmp[3*Nhf:4*Nhf])))
                print('diff v ==> ',np.max(np.abs(self.X_save_hf[2*Nhf:3*Nhf, i]-X_tmp[2*Nhf:3*Nhf])),np.min(np.abs(self.X_save_hf[0:Nhf, i]-X_tmp[3*Nhf:4*Nhf])))
                YY[i]=np.max(np.abs(self.X_save_hf[2*Nhf:3*Nhf, i]-X_tmp[2*Nhf:3*Nhf]))
                LT = self.t2d.get('MODEL.LT')
                print('At the end of loop LT = ',LT)
                if np.mod(i, 100) == 0:
                    np.savez_compressed(self.res_path+os.sep+self.root+'_X_save_h_prim_N_resolution_extern.npz',X_save = self.X_save)
        self.comm.Barrier()
        self.t2d.finalize()
        del(self.t2d)
        self.comm.Barrier()
        plt.plot(YYY,YY)
        print(YY)
        plt.show()
        plt.savefig('graphique.png')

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
    from os import path, sep, chdir, getcwd, makedirs
    
    StudyFiles = {'t2d.f'  :'user_fortran',\
                  't2d.cas':'t2d_bump_FE.cas',\
                  't2d.geo':'geo_bump.slf',\
                  't2d.cli':'geo_bump_flu.cli'}
    
    comm = MPI.COMM_WORLD
    case_dir = getcwd()
    res_path = getcwd()+sep+'Resultats'

    if not path.exists(res_path):
        makedirs(res_path)
        print('The result directory is created')
    
    tmp_path='/tmp'
    etude = StudyTelemac2D(StudyFiles,case_dir, res_path,tmp_path=tmp_path,comm=comm)
    etude.telemac_save_snapshot()
    etude.compute_telemac_system()
