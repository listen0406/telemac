#!/usr/bin/env python3
"""
This script is used to run N simulations of Telemac2d code.
"""
import os
import sys
import copy
import time
from mpi4py import MPI
import numpy as np
from telapy.tools.study_t2d_driven import Telemac2DStudy
from telapy.tools.driven_utils import global_except_hook
from telapy.tools.ensemble_utils import EnsFields, EnsObs
from Garonne_1981 import Garonne

def main():
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # CHOICE OF THE CONFIGURATION
    #
    # configuration = 'Garonne_1981_flood'
    configuration = 'Channel'
    
    # ================================================
    # USER SETTINGS
    # ------------------------------------------------
    # EnKF
    # ----

    # Ensemble size
    if configuration == 'Garonne_1981_flood':
        ens_size = 10
    if configuration == 'Channel':
        ens_size = 48

    # First position in the perturbation data base
    ens_first = 0

    # Perturbation law ('Uniform' or 'Normal')
    ens_sampling_law = 'Uniform'

    # Stochastic EnKF
    stochastic_EnKF = False

    # Verbosity
    verbose_EnKF = False

    # Debug mode
    debug_EnKF = False

    # Windows length
    if configuration == 'Garonne_1981_flood':
        win_length = 43200.
    if configuration == 'Channel':
        win_length = 7200.

    # Spinup length for state/params balance (no assimilation during spinup)
    if configuration == 'Garonne_1981_flood':
        win_spinup_length = 10800.
    if configuration == 'Channel':
        win_spinup_length = 1800.

    # Windows shift
    win_shift = win_length - win_spinup_length

    # ------------------------------------------------
    # Model
    # -----
    # User defined procedure for model tuning
    model_tuning = None

    # Study instanciation settings for all kinds of runs
    if configuration == 'Garonne_1981_flood':
        settings = {'cas file': os.path.join('Garonne_1981_flood', 't2d_garonne_zonal.cas'),
                    'mpi procs': 6,
                    'res file': 'sortie_gar.slf',
                    'user procedure': model_tuning,
                    'workdir prefix': os.path.join('workspace', 'test_study_ens')}
    if configuration == 'Channel':
         settings = {'cas file': os.path.join('2d_rect', 'T2DCAS'),
                    'mpi procs': 2,
                    'res file': 'sortie_2dr.slf',
                    'user procedure': model_tuning,
                    'workdir prefix': os.path.join('workspace', 'test_study_2dr')}

    # ------------------------------------------------
    # Perturbations
    # -------------

    # User defined procedure for mapping perturbations (or increment)
    
    ks_area_file = os.path.realpath(os.path.join('Garonne_1981_flood', 'ks_area.txt'))
    if configuration == 'Garonne_1981_flood':
        pert_config = Garonne(ks_area_file=ks_area_file,
                              map_switch={'Ks': [True, True, True, True],
                                          'Q': False})
    if configuration == 'Channel':
        pert_config = Garonne(ks_area_file=ks_area_file,
                              map_switch={'Ks': [True],
                                          'Q': False})
    pert_mapper = pert_config.static_ks_q

    # ------------------------------------------------
    # Observations
    # ------------

    # Obs Err std  (computed as r = max(fraction*obs, fixed min)
    R_rms = {}
    R_rms['H'] = {}
    R_rms['H']['proportional'] = 0.02 # fraction of observed value
    R_rms['H']['fixed_min']    = 0.01 # absolute value in meters

    # Observation frequency
    obs_freq = 900.

    # First observed time
    obs_first_time = win_spinup_length

    # Observation network

    if configuration == 'Garonne_1981_flood':
        pos = {'pos':[(437850.  , 234106.6 ),   #Tonneins
                      (431641.5 , 236843.9 ),   #Mas d'agenais pont mineur
                      (426633.21, 246704.33),   #Marmande Vigicrue
                      (423811.  , 246509.  ),   #Flood Plain Marmande
                      (417461.  , 249370.  ),   #Meilhan sur Garonne Lit Mineur
                      (412138.  , 255882.  )]}  #La Reole
    if configuration == 'Channel':
        pos = {'pos':[( 500. , 50. ),
                      (1500. , 50. ),   
                      (2500. , 50. ),   
                      (3500. , 50. ),   
                      (4500. , 50. )]}  
    obs = {'H': {},
           'Properties': {'time origin': 'model'}
           # Time relative to model restart
       }
    #AP NOTICE that rather than building the observation by entering in the
    #AP dictionary only the ones in the window and after the spinup
    #AP one could keep a generic full observation database but tell
    #AP a t2d run not to load observations in the spinup time.
    t = obs_first_time
    while t <= win_length:
        obs['H'][t] = copy.deepcopy(pos)
        t += obs_freq

    # ================================================

    # Study instance
    log_lvl = 'INFO'
    if debug_EnKF:
        verbose_EnKF = True
        log_lvl = 'DEBUG'
    study = Telemac2DStudy(settings,
                           comm=MPI.COMM_WORLD,
                           log_lvl=log_lvl)

    # Generate sample perturbations only on master
    ens_pert = []  # Prepared empty on other processors (could be set to None)
    true_param = []  # Prepared empty on other processors (could be set to None)
    if study.master:
        # Choose the "True parameters" for the nature run
        if configuration == 'Garonne_1981_flood':
            true_param = np.array([18., 48., 41., 43.])
        if configuration == 'Channel':
            true_param = np.array([35.])
        true_param = true_param[pert_config.map_switch['Ks']]
        if debug_EnKF:
            print ('true_param', true_param)
        # Create the perturbation set for the ensemble run
        nb_Ks =  np.count_nonzero(np.array(pert_config.map_switch['Ks'], dtype=np.bool))
        if configuration == 'Garonne_1981_flood':
            dists_U = np.array([(14, 20), (40, 50), (33, 43), (35,45)] )
            mean_sigma_N = np.array([(17, 3), (45, 5), (38, 5), (40, 5)])
        if configuration == 'Channel':
            dists_U = np.array([(23.589, 37.589)])
            mean_sigma_N = np.array([(30.589, 5.0)])
        if ens_sampling_law == 'Uniform':
            min_U_Ks = dists_U[pert_config.map_switch['Ks']][:,0]
            max_U_Ks = dists_U[pert_config.map_switch['Ks']][:,1]
            ens_pert = np.random.uniform(min_U_Ks, max_U_Ks,[ens_size, nb_Ks])
        if ens_sampling_law == 'Normal':
            loc_N_Ks = mean_sigma_N[pert_config.map_switch['Ks']][:,0]
            sca_N_Ks = mean_sigma_N[pert_config.map_switch['Ks']][:,1]
            ens_pert = np.random.normal(loc_N_Ks, sca_N_Ks,[ens_size, nb_Ks])
        if debug_EnKF:
            print ('ens_pert=', ens_pert)
        # Validate the pertubation
        if not pert_mapper(None, ens_pert[0], validate=True):
            raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                            "does not comply with mapper config",
                            pert_mapper(None, None, descr=True),
                            " STOP")

    # EnsFields not used for EnKF
    fields = {}
    if study.master:
        fields = None

    # Generate the reference for observations (perfect case)
    study.single_run({'results dir': 'res_study_true',
                      'run length': win_length,
                      'slf freq': obs_freq},
                     true_param,
                     pert_mapper,
                     fields,
                     obs)

    # Assign Obs val and rms
    if study.master:
        study.Hx.summary('Single run', shapes=True, minmax=True)
        true_obs = copy.deepcopy(study.Hx)
        for v in study.Hx.vars:
            for t in study.Hx[v]:
                if verbose_EnKF:
                    print('True obs values for {} at {}\n'.format(v,t),\
                          true_obs[v][t]['Hx'])
                obs[v][t]['val'] = true_obs[v][t]['Hx']
                obs[v][t]['std'] = np.maximum(R_rms[v]['proportional']*
                                              np.abs(np.array(obs[v][t]['val'])),
                                              np.full(len(obs[v][t]['val']),
                                                      R_rms[v]['fixed_min'],
                                                      dtype=np.float64))


    # Ensemble run with a list of perturbations
    if study.master:
        startti = time.time()
    study.ensemble_run({'results dir': 'res_study_ens',
                        'results prefix': 'member',
                        'first member': ens_first,
                        'run length': win_length,
                        'slf freq': 900,
                        #'slf timelist': [win_shift],
                        'slf final': False,
                        'png plots': False},
                       ens_pert,
                       pert_mapper,
                       fields,
                       obs)
    if study.master:
        print("Ensemble run took {:.3f} sec.".format(time.time() - startti))

        study.Hx.summary('Ensemble obs', shapes=False)

        #AP study.Hx.save(os.path.join('res_study_ens',
        #AP                            'ens_obs_{:05d}_{:05d}.pkl'.format(ens_first, ens_first + ens_size - 1)))

        #AP ens_obs are the observation related fields issued from an ensemble
        #AP In this test they are taken from a single ensemble run
        #AP but they could be loaded from one or more files if offline
        ens_obs = study.Hx
        Ne = len(ens_obs.members)
        Nobs = ens_obs.full_size

        if verbose_EnKF:
            print('Total obs vector size is {}'.format(Nobs))
            print('flattened yo\n',ens_obs.flatten('val'))
            print('flattened Hxb\n',ens_obs.flatten('Hx'))

        Hxb = ens_obs.flatten('Hx')
        Hxb_mean = ens_obs.flatten('Hx mean')
        if verbose_EnKF:
            print('flattened Hx mean\n',Hxb_mean)
            print('True obs\n',true_obs.flatten('Hx'))

        HBHT = 0
        for s in range(Ne):
            Hxb_an = Hxb[s,:] - Hxb_mean
            HBHT += np.outer(Hxb_an,Hxb_an)
        HBHT /= (Ne - 1)
        if verbose_EnKF:
            print('HBHT\n',HBHT)

        R = np.diag(np.power(ens_obs.flatten('std'),2))
        if verbose_EnKF:
            print ('flattened Obs std',ens_obs.flatten('std'))
            print ('R matrix\n', R)

        Sinv = np.linalg.inv(HBHT+R)
        if verbose_EnKF:
            print ('S inverse matrix\n', Sinv)

        xb = ens_pert
        xb_mean = ens_pert.mean(axis=0)

        BHT = 0
        for s in range(Ne):
            BHT += np.outer(xb[s,:] - xb_mean, Hxb[s,:] - Hxb_mean)
        BHT /= (Ne - 1)

        # Kalman gain
        K = np.dot(BHT, Sinv)
        if verbose_EnKF:
            print ('K matrix\n',K)

        # Increments
        d = ens_obs.flatten('Misfit')
        if stochastic_EnKF:
            print('Stochastic EnKF')
            eps_o = np.random.multivariate_normal([0]*Nobs, R, Ne)
            d += eps_o

        xa = np.copy(xb)
        for s in range(Ne):
            xa[s,:] += np.dot(K, d[s,:])
        print('x_b\n',xb)
        print('x_a\n',xa)

        print('\nx_b mean\n',xb.mean(axis=0))
        print('x_a mean\n',xa.mean(axis=0))
        print('True parameters\n', true_param)
        print('\nx_b std\n',xb.std(axis=0))
        print('x_a std\n',xa.std(axis=0))



##############################################

if __name__ == '__main__':
    main()
