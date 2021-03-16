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
from telapy.tools.enkf_utils import EnKF, ObsErr, Control
from Garonne_EnKF import Garonne

def enkf_window(curr_win=0):
    """
    Run a single EnKF window with T2D
    @param curr win (int or date) current window identifier
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # ================================================================================== #
    # USER SETTINGS
    # ------------------------------------------------
    # Main switches
    # -------------
    # Nature run for synthetic obs generation
    generate_synthetic_obs = True
    # Run the ensemble or read the results from file
    run_ensemble = True
    # Run analysis (with the mean analysis ens. control)
    run_analysis = True

    # ------------------------------------------------
    # EnKF
    # ----
        
    enkf = EnKF({"Ensemble size": 10,
                 "Cycling" : {"Time origin" : '1981-12-12T00:00:00',
                              "First date"  : '1981-12-13T00:00:00',
                              "Assimilation length" : 'PT12H',
                              "Analysis length" : 'PT12H',
                              "Balance length" : 'PT3H'},
                 "Analysis anomalies update method" : 'DEnKF',
                 "Analysis anomalies inflation factor" : None,
                 "Background anomalies from" : 'Persistence',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Garonne_1981_flood',
                 "Ensemble analysis" : False,
                 "Analysis output frequency" : 900.})
            
    # ------------------------------------------------
    # Cycling
    # -------

    if isinstance(curr_win, int):
        assim_win = enkf.window_at_cycle(curr_win)
    else:
        assim_win = enkf.window_at_date(curr_win)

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
        # Study instanciation settings for all kinds of runs
        settings = {'cas file': os.path.join('Garonne_1981_flood', 't2d_garonne_zonal.cas'),
                    'mpi procs': 6,
                    'res file': 'sortie_gar.slf',
                    'user procedure': None,
                    'workdir prefix': os.path.join('workspace', 'Garonne_Enkf')}

    # ------------------------------------------------
    # Control and its perturbations
    # -----------------------------
   
    if run_ensemble or run_analysis:
        ks_area_file = os.path.realpath(os.path.join('Garonne_1981_flood', 'ks_area.txt'))
        liquid_boundary_file = os.path.realpath(os.path.join('Garonne_1981_flood', 'Hydro_Tonneins_1981.txt'))
        pert_config = Garonne(ks_area_file=ks_area_file,
                              liquid_boundary_file=liquid_boundary_file,
                              ctrl_id =  ['Ks', 'Ks', 'Ks', 'Ks', 'Q',   'Q',   'Q'],
                              map_switch=[True, True, True, True, False, False, False],
                              valid_range=[(8.,34),(15.,60.),(15.,60.),(15.,60.), (0.4,2.5),(-300,300),(-7200,7200)])

        ctrl = Control({'initial background': [17, 45, 38, 40, 1.0, 0.0, 0.0],
                        'perturbations configuration': pert_config,
                        'perturbations mapper': pert_config.static_ks_dyn_q,
                        'perturbations law': ['Uniform','Uniform','Uniform','Uniform','Normal','Normal','Normal'],
                        'perturbations sigma': [3., 5., 5., 5., 0.06, 100, 900]})
        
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
                       "Flood Plain Marmande",          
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
        obs = enkf.select_obs_in_win(in_obs)
        
        # Study instance
        study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
        master_proc = study.master
    else:
        master_proc = MPI.COMM_WORLD.rank == 0

    if master_proc:
        print("\nEnKF assimilation window {} at {}\n ".format(enkf.assim_win.cycle,
                                                         enkf.assim_win.current_date.isoformat()))

    if run_ensemble:
        # Generate sample perturbations only on master
        ens_pert = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            ens_pert = enkf.perturbed_control(ctrl)

    if run_ensemble and generate_synthetic_obs:
        true_param = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            # Choose the "True parameters" for the nature run
            true_params = np.array([18., 48., 41., 43., 1., 0., 0.])
            true_param = true_params[pert_config.map_switch]
            if hasattr(pert_config, "enforce_range"):
                true_param = pert_config.enforce_range(true_param)
            if enkf.debug:
                print ('true_param', true_param)
                
        # Nature run
        if study.master:
            startti = time.time()
        study.single_run(enkf.nature_run_settings(), true_param, ctrl.pert_mapper, obs=obs)
        if study.master:
            print("Nature run took {:.3f} sec.".format(time.time() - startti))
            study.Hx.summary('Nature run', shapes=False, minmax=False)
        
        # Assign Obs val and rms
        if study.master:
            # Simulate two faulty measurements to be discarded
            for t in study.Hx.times_list('Z'):
                for i, id in enumerate(study.Hx['Z'][t]['id']):
                    if id == 'SWOT Node 23214100020011' or id == 'SWOT Node 23214100020351':
                        study.Hx['Z'][t]['Hx'][i] *= 10.
            obs = enkf.assign_osse_obs(study.Hx,osse_noise=0.02)

    if run_ensemble:
        # Ensemble run with a list of perturbations
        if study.master:
            startti = time.time()
            
        settings = enkf.background_run_settings()
        study.ensemble_run(settings, ens_pert, ctrl.pert_mapper, obs=obs)
        
        if study.master:
            print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
            ens_obs = enkf.save_background_obs(study.Hx)
            ens_obs.summary('Ensemble obs', shapes=False)
    else:
        # Load a previously computed ensemble
        ens_obs = {}
        if master_proc:
            resdir = os.path.join(enkf.top_resdir,'bkg_'+assim_win.tstamp)
            ensstr = '{:05d}_{:05d}'.format(0,enkf.ens_size - 1)
            ens_obs = EnsObs.load(os.path.join(resdir,'bkg_ens_'+ensstr+'.pkl'))
            if run_analysis:
                obs.values_from(ens_obs)

    # EnKf  
    if master_proc:
        if run_ensemble and generate_synthetic_obs:
            print('True parameters\n', true_param)
            if enkf.verbose:
                print('True obs\n',obs.flatten('Hx',flag='assim'))
            print('')
        
    if master_proc:
        # Update the obs rms if prescribed and discard observations if required
        ens_obs = enkf.set_obs_err(ens_obs,obs_err)
        # Compute the analysis
        xa = enkf.enkf_analysis(ens_obs,ctrl)

    if run_analysis:
        if study.master:
            # Inherit the observation flags from the ensemble run with discarded observations
            obs.flags_from(ens_obs)
            
        settings = enkf.analysis_run_settings()
        ana_param = []
        if study.master:
            startti = time.time()
            
        if enkf.ensemble_analysis:
            if study.master:
                ana_param = xa
            study.ensemble_run(settings, ana_param, ctrl.pert_mapper, obs=obs)
            if study.master:
                ana_obs = enkf.save_analysis_obs(study.Hx)
        else:
            if study.master:
                ana_param = xa.mean(axis=0)
            study.single_run(settings, ana_param, ctrl.pert_mapper, obs=obs)
            if study.master:
                ana_obs = enkf.save_analysis_obs(study.Hx)

        if study.master:
            print("Analysis run took {:.3f} sec.".format(time.time() - startti))
            ana_obs.summary('Analysis', shapes=False, minmax=True)
            print("\nCompleted Analysis Run for window {}\n".format(curr_win),flush=True)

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
    for curr_win in range(first_win, int(last_win+1)):
        enkf_window(curr_win)
