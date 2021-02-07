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
import datetime
import isodate
from telapy.tools.study_t2d_driven import Telemac2DStudy
from telapy.tools.driven_utils import global_except_hook
from telapy.tools.ensemble_utils import EnsObs
from telapy.tools.da_dapper import GaussRV, UniRV, CovMat, EnKF_analysis, set_seed, mean0
from Garonne_1981 import Garonne

def main(first_win=0,last_win=0):
    for curr_win in range(first_win, int(last_win+1)):
        one_win(curr_win)
    
def one_win(curr_win=0):
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # CHOICE OF THE CONFIGURATION
    #
    configuration = 'Garonne_1981_flood'
    #configuration = 'Channel'
    
    # ================================================================================== #
    # USER SETTINGS
    # ------------------------------------------------
    # EnKF
    # ----

    # Choice of the method
    use_dapper = True
    
    # Ensemble size
    if configuration == 'Garonne_1981_flood':
        ens_size = 10
    if configuration == 'Channel':
        ens_size = 24

    # First position in the perturbation data base
    ens_first = 0

    # Nature run for synthetic obs generation
    generate_synthetic_obs = True
    noise_on_obs = 0.05 # Fraction of noise (None or 0.0 for perfect observations)

    # Run the ensemble or read the results from file
    run_ensemble = True

    # Run analysis (with the mean analysis ens. control)
    run_analysis = True
    ensemble_analysis = False

    # Update method: relevant only for dapper
    # Choices:  'Persist' 'Persist Ident' 'Persist Sample [Uniform|Normal]'
    #           'PertObs' 'DEnKF'
    #           'Sqrt' 'Sqrt svd' 'Sqrt explicit' 'Sqrt sS' 'Sqrt other'
    #           'Serial ' 'Serial Stoch', 'Serial ESOPS', 'Serial Var1' 
    upd_ana = 'DEnKF'
    
    # Fraction of analysis variance to be used in new perturbations (in [0.,1.])
    xa_anom_wgt = 0.3
    
    # Perturbation law ('Uniform' or 'Normal')
    ens_sampling_law = 'Uniform'
    draw_perturbations = True
    reproductible_draws = True
    if configuration == 'Garonne_1981_flood' and ens_size not in [4,10,24,48]:
        draw_perturbations = True
    if configuration == 'Garonne_1981_flood' and ens_size not in [12,24,48,96]:
        draw_perturbations = True

    # Obs rejection threshold in multiples of obs rms
    #     set to None for deactivating quality control
    obs_err_tshold = 8.

    # Stochastic EnKF
    stochastic_EnKF = False

    # Verbosity
    verbose_EnKF = False

    # Debug mode
    debug_EnKF = False

    # ------------------------------------------------
    # Random setup
    # --------------
    if reproductible_draws:
        if use_dapper:
            set_seed((curr_win+1)*3000)
        else:
            np.random.seed((curr_win+1)*3000)
            
    # ------------------------------------------------
    # Cycling
    # --------------
    if configuration == 'Garonne_1981_flood':
        exp_ref_date = datetime.datetime(1981,12,12,0,0,0)
        base_ref_date = datetime.datetime(1981,12,13,0,0,0)
    if configuration == 'Channel':
        exp_ref_date = datetime.datetime(2021,1,6,0,0,0)
        base_ref_date = datetime.datetime(2021,1,7,0,0,0)

    # Assim windows length
    if configuration == 'Garonne_1981_flood':
        win_assim_length = 43200.
    if configuration == 'Channel':
        win_assim_length = 7200.

    # Spinup length for state/params balance (no assimilation during spinup)
    if configuration == 'Garonne_1981_flood':
        win_spinup_length = 10800.
    if configuration == 'Channel':
        win_spinup_length = 1800.

    # Total window length
    win_length = win_spinup_length + win_assim_length

    # Time references for cycling
    ini_win = curr_win == 0
    base_date = base_ref_date + datetime.timedelta(seconds=curr_win*win_assim_length)
    base_time = (base_date - exp_ref_date).total_seconds()
    restart_date = base_date - datetime.timedelta(seconds=win_spinup_length)
    restart_time = (restart_date - exp_ref_date).total_seconds()

    # ------------------------------------------------
    # Model
    # -----
   
    if run_ensemble or run_analysis:
        # User defined procedure for model tuning
        model_tuning = None
        
        # Study instanciation settings for all kinds of runs
        if configuration == 'Garonne_1981_flood':
            settings = {'cas file': os.path.join('Garonne_1981_flood', 't2d_garonne_zonal.cas'),
                        'mpi procs': 6,
                        'res file': 'sortie_gar.slf',
                        'user procedure': model_tuning,
                        'workdir prefix': os.path.join('workspace', 'Garonne_Enkf')}
            out_freq_ana  = 900.
        if configuration == 'Channel':
            settings = {'cas file': os.path.join('2d_rect', 'T2DCAS'),
                        'mpi procs': 2,
                        'res file': 'sortie_2dr.slf',
                        'user procedure': model_tuning,
                        'workdir prefix': os.path.join('workspace', 'Channel_Enkf')}
            out_freq_ana  = 900.
            
    # ------------------------------------------------
    # Perturbations
    # -------------
   
    if run_ensemble or run_analysis:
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

    if run_ensemble or run_analysis:
        assim_insitu       = True
        assim_SWOT_Nodes   = True
        assim_SWOT_Reaches = True
        
        # Obs Err std  (computed as r = max(fraction*obs, fixed min)
        R_rms = {}
        R_rms['H'] = {}
        R_rms['H']['proportional'] = 0.05 # fraction of observed value
        R_rms['H']['fixed_min']    = 0.01 # absolute value in meters
        R_rms['Z'] = {}
        R_rms['Z']['proportional'] = 0.05 # fraction of observed value
        R_rms['Z']['fixed_min']    = 0.02 # absolute value in meters
        
        # Observation frequency
        obs_freq = 900.
        
        # Observation network
        
        if configuration == 'Garonne_1981_flood':
            pos = {'pos':[(437850.  , 234106.6 ), 
                          (431641.5 , 236843.9 ), 
                          (426633.21, 246704.33), 
                          (423811.  , 246509.  ), 
                          (417461.  , 249370.  ), 
                          (412138.  , 255882.  )],
                    'id': ["Tonneins",                      
                           "Mas d'agenais pont mineur",      
                           "Marmande Vigicrue",              
                           "Flood Plain Marmande ",          
                           "Meilhan sur Garonne Lit Min",
                           "La Reole"],  
                   'flag':['valid','valid','assim','assim','valid','assim']}
        if configuration == 'Channel':
            pos = {'pos':[( 500. , 50. ),
                          (1500. , 50. ),   
                          (2500. , 50. ),   
                          (3500. , 50. ),   
                          (4500. , 50. )],
                   'flag':['valid','assim','valid','assim','valid']}
        if assim_insitu and (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'H': {},
                          'Z': {}})
        if assim_insitu and not (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'H': {}})
        if not assim_insitu and (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'Z': {}})
        
        # Time reference
        in_obs['Properties']={'time origin': exp_ref_date.isoformat()}
        if assim_insitu:
            t = base_time - win_spinup_length
            while t <= base_time + win_assim_length:
                in_obs['H'][t] = copy.deepcopy(pos)
                t += obs_freq
        
        if configuration == 'Garonne_1981_flood':
            if assim_SWOT_Nodes:
                in_obs.join(EnsObs.load(os.path.join('Garonne_1981_flood','SWOT_Nodes_obs_1076400.pkl')))
            if assim_SWOT_Reaches:
                in_obs.join(EnsObs.load(os.path.join('Garonne_1981_flood','SWOT_Reaches_obs_1076400.pkl')))

    # ================================================================================== #

    tstamp = base_date.isoformat()
    if win_spinup_length > 0:
        tstamp += '-'+isodate.duration_isoformat(datetime.timedelta(seconds=win_spinup_length))
    tstamp += '+'+isodate.duration_isoformat(datetime.timedelta(seconds=win_assim_length))
    if not ini_win:
        prevtstamp = (base_date-datetime.timedelta(seconds=win_assim_length)).isoformat()
        if win_spinup_length > 0:
            prevtstamp += '-'+isodate.duration_isoformat(datetime.timedelta(seconds=win_spinup_length))
        prevtstamp += '+'+isodate.duration_isoformat(datetime.timedelta(seconds=win_assim_length))

    if run_ensemble or run_analysis:
        # Select observations in window and deactivate assimilation in the spinup interval
        obs = in_obs.select_daterange(begin = base_date-datetime.timedelta(seconds=win_spinup_length),
                                      end = base_date,
                                      set_time_origin = exp_ref_date)
        for v in obs.vars:
            for t in obs[v]:
                obs[v][t]['flag'] = ['valid'] * len(obs[v][t]['pos'])
        
        obs.join(in_obs.select_daterange(begin = base_date,
                                         end = base_date+datetime.timedelta(seconds=win_assim_length),
                                         set_time_origin = exp_ref_date))
        
        # Study instance
        log_lvl = 'INFO'
        if debug_EnKF:
            verbose_EnKF = True
            log_lvl = 'DEBUG'
        study = Telemac2DStudy(settings,
                               comm=MPI.COMM_WORLD,
                               log_lvl=log_lvl)

        # EnsFields not used for EnKF
        fields = {}
        if study.master:
            fields = None
        master_proc = study.master
    else:
        if MPI.COMM_WORLD.size > 1:
            master_proc = MPI.COMM_WORLD.rank == 0
        else:
            master_proc = True
            
    if run_ensemble:
        # Generate sample perturbations only on master
        ens_pert = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            if ini_win:
                if configuration == 'Garonne_1981_flood':
                    xb = np.array([17, 45, 38, 40],dtype=np.float64)
                if configuration == 'Channel':
                    xb = np.array([30.589],dtype=np.float64)
                xa_anom_wgt = 0.
                xa_anom = np.zeros(len(xb),dtype=np.float64)
            else:
                xa_anom_wgt = min(max(xa_anom_wgt,0.),1.)
                inpdir = os.path.join('res_'+configuration,'ana_'+prevtstamp)
                ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
                xb = np.load(os.path.join(inpdir,'ana_mean_xa_'+ensstr+'.npy'))
                xa_anom = np.load(os.path.join(inpdir,'ana_anomalies_'+ensstr+'.npy'))
                
            if draw_perturbations:
                # Create the perturbation set for the ensemble run
                nb_Ks =  np.count_nonzero(np.array(pert_config.map_switch['Ks'], dtype=np.bool))
                if configuration == 'Garonne_1981_flood':
                    dists_U = np.array([(-3., 3.), (-5., 5.), (-5., 5.), (-5., 5.)] )
                    mean_sigma_N = np.array([(0., 3.), (0, 5.), (0., 5.), (0., 5.)])
                if configuration == 'Channel':
                    dists_U = np.array([(-7., 7.)])
                    mean_sigma_N = np.array([(0., 5.)])
                if use_dapper:
                    sigma_pert = mean_sigma_N[pert_config.map_switch['Ks']][:,1]
                    if ens_sampling_law == 'Uniform':
                        ens_pert = UniRV(C=sigma_pert**2).sample(ens_size)
                    if ens_sampling_law == 'Normal':
                        ens_pert = GaussRV(C=sigma_pert**2).sample(ens_size)
                    # Recenter anomalies around 0 and account for N/(N-1) var. reduction
                    ens_pert = mean0(ens_pert)
                else:
                    if ens_sampling_law == 'Uniform':
                        min_U_Ks = dists_U[pert_config.map_switch['Ks']][:,0]
                        max_U_Ks = dists_U[pert_config.map_switch['Ks']][:,1]
                        ens_pert = np.random.uniform(min_U_Ks, max_U_Ks,[ens_size, nb_Ks])
                    if ens_sampling_law == 'Normal':
                        loc_N_Ks = mean_sigma_N[pert_config.map_switch['Ks']][:,0]
                        sca_N_Ks = mean_sigma_N[pert_config.map_switch['Ks']][:,1]
                        ens_pert = np.random.normal(loc_N_Ks, sca_N_Ks,[ens_size, nb_Ks])
                    # Recenter anomalies around 0 and account for N/(N-1) var. reduction
                    ens_pert = ens_pert - ens_pert.mean(0)
                    ens_pert *= np.sqrt(ens_size/(ens_size-1))
            else:
                if configuration == 'Garonne_1981_flood':
                    in_pert_file = os.path.join('Garonne_1981_flood','fixed_Ks_'+ens_sampling_law+'_anomalies_{}_members.npy'.format(ens_size))
                if configuration == 'Channel':
                    in_pert_file = os.path.join('2d_rect','fixed_Ks_'+ens_sampling_law+'_anomalies_{}_members.npy'.format(ens_size))
                ens_pert = np.load(in_pert_file)[ens_first:ens_first+ens_size,:]
            # Add 0 centered anomalies to background state
            ens_pert = xb + xa_anom_wgt * xa_anom + (1.-xa_anom_wgt) * ens_pert 
            if debug_EnKF:
                print ('ens_pert=', ens_pert)
            # Validate the pertubation
            if not pert_mapper(None, ens_pert[0], validate=True):
                raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                                "does not comply with mapper config",
                                pert_mapper(None, None, descr=True),
                                " STOP")

    if run_ensemble and generate_synthetic_obs:
        true_param = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            # Choose the "True parameters" for the nature run
            if configuration == 'Garonne_1981_flood':
                true_param_wins = [[18., 48., 41., 43.]]
            if configuration == 'Channel':
                true_param_wins = [[35.],[35.],[35.],[37.],[40.]]
            true_param = np.array(true_param_wins[curr_win % len(true_param_wins)],
                                  dtype=np.float64)
            true_param = true_param[pert_config.map_switch['Ks']]
            if debug_EnKF:
                print ('true_param', true_param)
        # Generate the reference for observations (perfect case)
        # Remove previous values of yo and its rms
        for v in obs:
            for t in obs[v]:
                if 'val' in obs[v][t]:
                    del obs[v][t]['val']
                if 'std' in obs[v][t]:
                    del obs[v][t]['std']
                
        # Nature run
        resdir = os.path.join('res_'+configuration,'tru_'+tstamp)
        if ini_win:
            inpdir = None
        else:
            inpdir = os.path.join('res_'+configuration,'tru_'+prevtstamp)
        if study.master:
            startti = time.time()
        study.single_run({'restart time': restart_time,
                          'restart dir': inpdir,
                          'results dir': resdir,
                          'run length': win_length,
                          'slf freq': obs_freq},
                         true_param,
                         pert_mapper,
                         fields,
                         obs)
        if study.master:
            print("Nature run took {:.3f} sec.".format(time.time() - startti))
        
        # Assign Obs val and rms
        if study.master:
            study.Hx.summary('Nature run', shapes=True, minmax=False)
            true_obs = copy.deepcopy(study.Hx)
            if noise_on_obs and noise_on_obs != 0.0:
                ynoise = GaussRV(C=(np.abs(true_obs.flatten('Hx'))*noise_on_obs)**2)
                ypert = ynoise.sample(N=1).squeeze()
            else:
                ypert = np.zeros(true_obs.full_size)
            obs['Properties'] = copy.deepcopy(true_obs['Properties'])
            pos = 0
            for v in study.Hx.vars:
                for t in study.Hx[v]:
                    if verbose_EnKF:
                        print('True obs values for {} at {}\n'.format(v,t),\
                              true_obs[v][t]['Hx'])
                    obs[v][t]['val'] = copy.deepcopy(true_obs[v][t]['Hx'])
                    obspert = ypert[pos:pos+true_obs[v][t]['Hx'].size]
                    if 'flag' in obs[v][t]:
                        mask = np.where(np.array(obs[v][t]['flag'])!='valid')
                        obs[v][t]['val'][mask] += obspert[mask]
                    else:
                        obs[v][t]['val'] += obspert
                    pos += true_obs[v][t]['Hx'].size
                    obs[v][t]['std'] = np.maximum(R_rms[v]['proportional']*
                                                  np.abs(np.array(obs[v][t]['val'])),
                                                  np.full(len(obs[v][t]['val']),
                                                          R_rms[v]['fixed_min'],
                                                          dtype=np.float64))
                    # Simulate two faulty measurements to be discarded
                    if configuration == 'Garonne_1981_flood':
                        for i, id in enumerate(obs[v][t]['id']):
                            if id == 'SWOT Node 23214100020011' or id == 'SWOT Node 23214100020351':
                               obs[v][t]['val'][i] *= 10.
            obs.save(os.path.join(resdir,'synthetic_obs.pkl'))
            obs.export(os.path.join(resdir,'synthetic_obs.geojson'))

    if run_ensemble:
        # Ensemble run with a list of perturbations
        resdir = os.path.join('res_'+configuration,'bkg_'+tstamp)
        if ini_win:
            inpdir = None
        else:
            inpdir = os.path.join('res_'+configuration,'ana_'+prevtstamp)
        if study.master:
            startti = time.time()
        study.ensemble_run({'restart time': restart_time,
                            'restart dir': inpdir,
                            'single restart': not ensemble_analysis,
                            'results dir': resdir,
                            'results prefix': 'member',
                            'first member': ens_first,
                            'run length': win_length,
                            'slf timelist': [win_assim_length],
                            'slf final': False,
                            'png plots': False},
                           ens_pert,
                           pert_mapper,
                           fields,
                           obs)
        
        if study.master:
            print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
            ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
            study.Hx.summary('Ensemble obs', shapes=False)
            study.Hx.save(os.path.join(resdir,'bkg_ens_'+ensstr+'.pkl'))
            study.Hx.export(os.path.join(resdir,'bkg_ens_'+ensstr+'.geojson'))
            ens_obs = study.Hx
    else:
        # Load a previously computed ensemble
        if master_proc:
            resdir = os.path.join('res_'+configuration,'bkg_'+tstamp)
            ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
            ens_obs = EnsObs.load(os.path.join(resdir,'bkg_ens_'+ensstr+'.pkl'))
            if run_analysis:
                for v in ens_obs.vars:
                    for t in ens_obs[v]:
                        obs[v][t]['val'] = ens_obs[v][t]['val']
                        obs[v][t]['std'] = ens_obs[v][t]['std']
        else:
            ens_obs = {}

    # EnKf  
    if master_proc:
        print('\nAssimilation starts at {}'.format(tstamp))
        Ne = len(ens_obs.members)
        print('Ensemble size is {}'.format(Ne))

        # Reject observations with misfit larger than a multiple of the misfit
        if obs_err_tshold:
            for v in ens_obs.vars:
                for t in ens_obs[v]:
                    for i in range(len(ens_obs[v][t]['pos'])):
                        if ens_obs[v][t]['flag'][i] == 'assim' and \
                           abs(ens_obs[v][t]['Misfit mean'][i]) > obs_err_tshold*ens_obs[v][t]['std'][i]:
                            if 'id' in ens_obs[v][t]:
                                obsid = ens_obs[v][t]['id'][i]
                            else:
                                obsid = 'of var {} nr {}'.format(v, i)
                            print('Obs selection: discarding obs {} at time {} Misfit {} rms {}'.format(obsid,
                                                                                                            t,abs(ens_obs[v][t]['Misfit mean'][i]),
                                                                                                            ens_obs[v][t]['std'][i]))
                            ens_obs[v][t]['flag'][i] = 'discard'
        Nobs = ens_obs.get_flagged_size(flag='assim')
        print('Total obs vector size is {}'.format(Nobs))

        xb = ens_obs['Properties']['Pert']
        Hxb = ens_obs.flatten('Hx',flag='assim')
        yo = ens_obs.flatten('val',flag='assim')
        y_rms = ens_obs.flatten('std',flag='assim')

        if verbose_EnKF:
            print('flattened yo\n',yo)
            print('flattened Hxb\n',Hxb)
            if run_ensemble and generate_synthetic_obs:
                print('True obs\n',true_obs.flatten('Hx',flag='assim'))
        
        if use_dapper:
            obserr = GaussRV(C=y_rms**2)
            if verbose_EnKF:
                print ('flattened Obs std',y_rms)
                print ('R matrix\n', obserr.C)

            xa = EnKF_analysis(xb, Hxb, obserr, yo, upd_ana)
            
        else:
            xb_mean = xb.mean(axis=0)
            Hxb_mean = ens_obs.flatten('Hx mean',flag='assim')
            if verbose_EnKF:
                print('flattened Hx mean\n',Hxb_mean)

            HBHT = 0
            for s in range(Ne):
                Hxb_an = Hxb[s,:] - Hxb_mean
                HBHT += np.outer(Hxb_an,Hxb_an)
            HBHT /= (Ne - 1)
            if verbose_EnKF:
                print('HBHT\n',HBHT)
            
            R = np.diag(np.power(y_rms,2))
            if verbose_EnKF:
                print ('flattened Obs std',y_rms)
                print ('R matrix\n', R)
            
            Sinv = np.linalg.inv(HBHT+R)
            if verbose_EnKF:
                print ('S inverse matrix\n', Sinv)
            
            BHT = 0
            for s in range(Ne):
                BHT += np.outer(xb[s,:] - xb_mean, Hxb[s,:] - Hxb_mean)
            BHT /= (Ne - 1)
            
            # Kalman gain
            K = np.dot(BHT, Sinv)
            if verbose_EnKF:
                print ('K matrix\n',K)
            
            # Increments
            d = ens_obs.flatten('Misfit',flag='assim')
            if stochastic_EnKF:
                print('Stochastic EnKF')
                eps_o = np.random.multivariate_normal([0]*Nobs, R, Ne)
                d += eps_o
            
            xa = np.copy(xb)
            for s in range(Ne):
                xa[s,:] += np.dot(K, d[s,:])

        if verbose_EnKF:
            print('x_b\n',xb)
            print('x_a\n',xa)

        if use_dapper:
            print('\nx_a update method {}'.format(upd_ana))            
        print('\nx_b mean\n',xb.mean(axis=0))
        print('x_a mean\n',xa.mean(axis=0))
        if run_ensemble and generate_synthetic_obs:
            print('True parameters\n', true_param)
        print('\nx_b std\n',xb.std(axis=0))
        print('x_a std\n',xa.std(axis=0))

        resdir = os.path.join('res_'+configuration,'ana_'+tstamp)
        ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
        if not os.path.exists(resdir):
            os.makedirs(resdir)
        np.save(os.path.join(resdir,'bkg_mean_xb_'+ensstr+'.npy'),xb.mean(0))
        np.save(os.path.join(resdir,'bkg_anomalies_'+ensstr+'.npy'),xb-xb.mean(0))
        np.save(os.path.join(resdir,'ana_mean_xa_'+ensstr+'.npy'),xa.mean(0))
        np.save(os.path.join(resdir,'ana_anomalies_'+ensstr+'.npy'),xa-xa.mean(0))        

    if run_analysis:
        if ini_win:
            inpdir = None
        else:
            inpdir = os.path.join('res_'+configuration,'ana_'+prevtstamp)
        if study.master:
            for v in obs.vars:
                for t in obs[v]:
                    obs[v][t]['flag'] = ens_obs[v][t]['flag']
        
        if ensemble_analysis:
            if not study.master:
                xa = []
            if study.master:
                startti = time.time()
            study.ensemble_run({'restart time': restart_time,
                                'restart dir': inpdir,
                                'results dir': resdir,
                                'results prefix': 'member',
                                'first member': ens_first,
                                'run length': win_length,
                                'slf freq': out_freq_ana,
                                'slf timelist': [win_assim_length]},
                               xa,
                               pert_mapper,
                               fields,
                               obs)
            if study.master:
                print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
                ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
                study.Hx.summary('Analysis', shapes=True, minmax=True)
                study.Hx.save(os.path.join(resdir,'ana_obs_'+ensstr+'.pkl'))
                study.Hx.export(os.path.join(resdir,'ana_obs_'+ensstr+'.geojson'))
                ens_obs = study.Hx
        else:
            ana_param = []
            if study.master:
                ana_param = xa.mean(axis=0)
            study.single_run({'restart time': restart_time,
                              'restart dir': inpdir,
                              'results dir': resdir,
                              'run length': win_length,
                              'slf freq': out_freq_ana,
                              'slf timelist': [win_assim_length]},
                             ana_param,
                             pert_mapper,
                             fields,
                             obs)
            if study.master:
                study.Hx.summary('Analysis', shapes=True, minmax=True)
                study.Hx.save(os.path.join(resdir,'analysis_obs.pkl'))
                study.Hx.export(os.path.join(resdir,'analysis_obs.geojson'))

##############################################

if __name__ == '__main__':
    if len(sys.argv) == 1:
        first_win = 0
        last_win = 0
    elif len(sys.argv) == 2:
        first_win = int(sys.argv[1])
        last_win = int(sys.argv[1])
    else:
        first_win = int(sys.argv[1])
        last_win = int(sys.argv[2])
    main(first_win, last_win)
