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
from telapy.tools.ensemble_utils import EnsObs
from telapy.tools.enkf_utils import AssimWin, EnKF, ObsErr
from telapy.tools.da_dapper import GaussRV, UniRV, CovMat, EnKF_analysis, set_seed, mean0
from Garonne_EnKF import Garonne

def main(first_win=0,last_win=0):
    for curr_win in range(first_win, int(last_win+1)):
        one_win(curr_win)
    
def one_win(curr_win=0):
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # CHOICE OF THE CONFIGURATION
    #
    configuration = 'Garonne_1981_flood'
    
    # ================================================================================== #
    # USER SETTINGS
    # ------------------------------------------------
    # EnKF
    # ----

    # Ensemble size
    ens_size = 10

    # First position in the perturbation data base
    ens_first = 0

    # Nature run for synthetic obs generation
    generate_synthetic_obs = True

    # Run the ensemble or read the results from file
    run_ensemble = True

    # Run analysis (with the mean analysis ens. control)
    run_analysis = True
    ensemble_analysis = False

    # Update method: (cf the DAPPER documentation for all the possible choices)
    # Choices:  'Persist' update the ens mean, but use the same anomalies as in bkg
    #           'PertObs' stochastic EnKF with R compliant obs perturbation
    #           'DEnKF'   deterministic (sakov'08)
    upd_ana = 'DEnKF'
    
    # Fraction of analysis variance to be used in new perturbations (in [0.,1.])
    xa_anom_wgt = 1.0
    
    # Perturbation draws
    draw_perturbations = True
    reproductible_draws = True
    if not draw_perturbations:
        in_pert_file = os.path.join('Garonne_1981_flood','fixed_Ks_anomalies_{}_members.npy'.format(ens_size))
        draw_perturbations = not os.path.isfile(in_pert_file)

    # ------------------------------------------------
    # Random setup
    # --------------
    # Should evolve into the 'once' 'any' choice from Smurf
    if reproductible_draws:
        set_seed((curr_win+1)*3000)

    # ------------------------------------------------
    # EnKF
    # --------------
        
    enkf = EnKF({"Results directory" : 'res_'+configuration,
                 "Ensemble analysis" : ensemble_analysis,
                 "Analysis output frequency" : 900.})
            
    # ------------------------------------------------
    # Cycling
    # --------------
    assim_win = AssimWin({"Time origin" : '1981-12-12T00:00:00',
                          "First date"  : '1981-12-13T00:00:00',
                          "Assimilation length" : 'PT12H',
                          "Analysis length" : 'PT6H',
                          "Balance length" : 'PT3H'})

    # Time references for current cycle
    assim_win.atCycle(curr_win)

    # ------------------------------------------------
    # Observation error (compulsory in case of nature run)
    # -----------------

    obs_err = ObsErr({'in situ':{'H':{'kind': 'proportional',
                                      'coeff': 0.05,
                                      'fixed min': 0.01,
                                      'misfit threshold': 8.}},
                      'swot':{'Z':{'kind': 'proportional',
                                   'coeff': 0.05,
                                   'fixed min': 0.02,
                                   'misfit threshold': 8.}}})
    
    # ------------------------------------------------
    # Model
    # -----
   
    if run_ensemble or run_analysis:
        # User defined procedure for model tuning
        model_tuning = None
        
        # Study instanciation settings for all kinds of runs
        settings = {'cas file': os.path.join('Garonne_1981_flood', 't2d_garonne_zonal.cas'),
                    'mpi procs': 6,
                    'res file': 'sortie_gar.slf',
                    'user procedure': model_tuning,
                    'workdir prefix': os.path.join('workspace', 'Garonne_Enkf')}

    # ------------------------------------------------
    # Perturbations
    # -------------
   
    if run_ensemble or run_analysis:
        # Initial parameters values
        xb = np.array([17, 45, 38, 40],dtype=np.float64)
            
        # User defined procedure for mapping perturbations (or increment)
        ks_area_file = os.path.realpath(os.path.join('Garonne_1981_flood', 'ks_area.txt'))
        pert_config = Garonne(ks_area_file=ks_area_file,
                              map_switch={'Ks': [True, True, True, True],
                                          'Q': [False, False, False]},
                              valid_range={'Ks': [(8.,34),(15.,60.),(15.,60.),(15.,60.)],
                                           'Q': [(0.4,2.5),(-300,300),(-7200,7200)]})
        sigma_pert = np.array([3.,5.,5.,5.])
        law_pert  = ['Uniform','Uniform','Uniform','Uniform']
        sigma_pert = sigma_pert[pert_config.map_switch['Ks']]
        law_pert = np.array(law_pert)[pert_config.map_switch['Ks']]
        pert_mapper = pert_config.static_ks_dyn_q

    # ------------------------------------------------
    # Observations
    # ------------

    if run_ensemble or run_analysis:

        assim_insitu       = True
        assim_SWOT_Nodes   = True
        assim_SWOT_Reaches = True
        
        # Observation frequency
        obs_freq = 900.
        
        # Observation network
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
        if assim_insitu and (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'H': {},
                          'Z': {}})
        if assim_insitu and not (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'H': {}})
        if not assim_insitu and (assim_SWOT_Nodes or assim_SWOT_Reaches):
            in_obs = EnsObs({'Z': {}})
        
        # Time reference
        in_obs['Properties']={'time origin': assim_win.time_origin.isoformat()}
        if assim_insitu:
            t = assim_win.run_time_range[0]
            while t <= assim_win.run_time_range[1]:
                in_obs['H'][t] = copy.deepcopy(pos)
                t += obs_freq
        
        if assim_SWOT_Nodes:
            in_obs.join(EnsObs.load(os.path.join('Garonne_1981_flood','SWOT_Nodes_obs_1076400.pkl')))
        if assim_SWOT_Reaches:
            in_obs.join(EnsObs.load(os.path.join('Garonne_1981_flood','SWOT_Reaches_obs_1076400.pkl')))

    # ================================================================================== #

    if run_ensemble or run_analysis:
        # Select observations in window and deactivate assimilation in the spinup interval
        obs = enkf.select_obs_in_win(in_obs,assim_win)
        
        # Study instance
        study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
        master_proc = study.master
    else:
        master_proc = MPI.COMM_WORLD.rank == 0
            
    if run_ensemble:
        # Generate sample perturbations only on master
        ens_pert = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            if assim_win.ini_cycle:
                xa_anom_wgt = 0.
                xa_anom = np.zeros(len(xb),dtype=np.float64)
            else:
                xa_anom_wgt = min(max(xa_anom_wgt,0.),1.)
                inpdir = os.path.join('res_'+configuration,'ana_'+assim_win.prevtstamp)
                ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
                xb = np.load(os.path.join(inpdir,'ana_mean_xa_'+ensstr+'.npy'))
                xa_anom = np.load(os.path.join(inpdir,'ana_anomalies_'+ensstr+'.npy'))
                
            if draw_perturbations:
                # Create the perturbation set for the ensemble run
                mask_uni = np.where(law_pert=='Uniform')[0]
                nb_uni = len(mask_uni)
                mask_norm = np.where(law_pert=='Normal')[0]
                nb_norm = len(mask_norm)
                ens_pert = np.zeros((ens_size,nb_uni+nb_norm))
                if nb_uni > 0:
                    ens_pert[:,mask_uni] = UniRV(C=sigma_pert[mask_uni]**2).sample(ens_size)
                if nb_norm > 0:
                    ens_pert[:,mask_norm] = GaussRV(C=sigma_pert[mask_norm]**2).sample(ens_size)
                # Recenter anomalies around 0 and account for N/(N-1) var. reduction
                ens_pert = mean0(ens_pert)
            else:
                ens_pert = np.load(in_pert_file)[ens_first:ens_first+ens_size,:]
            # Add 0 centered anomalies to background state
            ens_pert = xb + xa_anom_wgt * xa_anom + (1.-xa_anom_wgt) * ens_pert 
            if hasattr(pert_config, "enforce_range"):
                ens_pert = pert_config.enforce_range(ens_pert)
            if enkf.debug:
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
            true_params = np.array([18., 48., 41., 43.])
            true_param = true_params[pert_config.map_switch['Ks']]
            if hasattr(pert_config, "enforce_range"):
                true_param = pert_config.enforce_range(true_param)
            if enkf.debug:
                print ('true_param', true_param)
                
        # Nature run
        if study.master:
            startti = time.time()
        study.single_run(enkf.nature_run_settings(assim_win), true_param, pert_mapper, obs=obs)
        if study.master:
            print("Nature run took {:.3f} sec.".format(time.time() - startti))
            study.Hx.summary('Nature run', shapes=True, minmax=False)
        
        # Assign Obs val and rms
        if study.master:
            # Simulate two faulty measurements to be discarded
            for t in study.Hx.times_list('Z'):
                for i, id in enumerate(study.Hx['Z'][t]['id']):
                    if id == 'SWOT Node 23214100020011' or id == 'SWOT Node 23214100020351':
                        study.Hx['Z'][t]['Hx'][i] *= 10.
            obs = enkf.assign_osse_obs(study.Hx,assim_win,osse_noise=0.02)

    if run_ensemble:
        # Ensemble run with a list of perturbations
        if study.master:
            startti = time.time()
            
        settings = enkf.background_run_settings(assim_win)
        settings['first member'] = ens_first
        study.ensemble_run(settings, ens_pert, pert_mapper, obs=obs)
        
        if study.master:
            print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
            ens_obs = enkf.save_background_obs(study.Hx,assim_win,ens_first,ens_size)
            ens_obs.summary('Ensemble obs', shapes=False)
    else:
        # Load a previously computed ensemble
        ens_obs = {}
        if master_proc:
            resdir = os.path.join('res_'+configuration,'bkg_'+assim_win.tstamp)
            ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
            ens_obs = EnsObs.load(os.path.join(resdir,'bkg_ens_'+ensstr+'.pkl'))
            if run_analysis:
                obs.values_from(ens_obs)

    # EnKf  
    if master_proc:
        print('\nAssimilation starts at {}'.format(assim_win.tstamp))
        Ne = len(ens_obs.members)
        print('Ensemble size is {}'.format(Ne))

        # Update the obs rms if prescribed and discard observations if required
        ens_obs = enkf.set_obs_err(ens_obs,obs_err,assim_win)
        Nobs = ens_obs.get_flagged_size(flag='assim')
        print('Total obs vector size is {}'.format(Nobs))

        xb = ens_obs['Properties']['Pert']
        Hxb = ens_obs.flatten('Hx',flag='assim')
        yo = ens_obs.flatten('val',flag='assim')
        y_rms = ens_obs.flatten('std',flag='assim')

        if enkf.verbose:
            print('flattened yo\n',yo)
            print('flattened Hxb\n',Hxb)
            if run_ensemble and generate_synthetic_obs:
                print('True obs\n',true_obs.flatten('Hx',flag='assim'))
        
        obserr = GaussRV(C=y_rms**2)
        if enkf.verbose:
            print ('flattened Obs std',y_rms)
            print ('R matrix\n', obserr.C)

        xa = EnKF_analysis(xb, Hxb, obserr, yo, upd_ana)
         
        if hasattr(pert_config, "enforce_range"):
            xa = pert_config.enforce_range(xa)

        if enkf.verbose:
            print('x_b\n',xb)
            print('x_a\n',xa)

        print('\nx_a update method {}'.format(upd_ana))            
        print('\nx_b mean\n',xb.mean(axis=0))
        print('x_a mean\n',xa.mean(axis=0))
        if run_ensemble and generate_synthetic_obs:
            print('True parameters\n', true_param)
        print('\nx_b std\n',xb.std(axis=0))
        print('x_a std\n',xa.std(axis=0))

        resdir = os.path.join('res_'+configuration,'ana_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(ens_first,ens_first + ens_size - 1)
        if not os.path.exists(resdir):
            os.makedirs(resdir)
        np.save(os.path.join(resdir,'bkg_mean_xb_'+ensstr+'.npy'),xb.mean(0))
        np.save(os.path.join(resdir,'bkg_anomalies_'+ensstr+'.npy'),xb-xb.mean(0))
        np.save(os.path.join(resdir,'ana_mean_xa_'+ensstr+'.npy'),xa.mean(0))
        np.save(os.path.join(resdir,'ana_anomalies_'+ensstr+'.npy'),xa-xa.mean(0))        

    if run_analysis:
        if study.master:
            # Inherit the observation flags from the ensemble run with discarded observations
            obs.flags_from(ens_obs)
            
        settings = enkf.analysis_run_settings(assim_win)
        ana_param = []
        if study.master:
            startti = time.time()
            
        if ensemble_analysis:
            if study.master:
                ana_param = xa
            settings['first member'] = ens_first
            study.ensemble_run(settings, ana_param, pert_mapper, obs=obs)
            if study.master:
                ana_obs = enkf.save_analysis_obs(study.Hx,assim_win,ens_first,ens_size)
        else:
            if study.master:
                ana_param = xa.mean(axis=0)
            study.single_run(settings, ana_param, pert_mapper, obs=obs)
            if study.master:
                ana_obs = enkf.save_analysis_obs(study.Hx,assim_win)

        if study.master:
            print("Analysis run took {:.3f} sec.".format(time.time() - startti))
            ana_obs.summary('Analysis', shapes=True, minmax=True)
            print("\nCompleted Analysis Run for window {}".format(curr_win),flush=True)

    if run_ensemble or run_analysis:
        del study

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
