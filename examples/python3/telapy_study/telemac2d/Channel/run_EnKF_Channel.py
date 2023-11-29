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
from Channel_EnKF import Channel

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
    run_background = True
    # Run analysis
    run_analysis = True
    # Run forecast
    run_forecast = True
    #QBS - extra_mean_background
    run_extra_mean_background = True
    
    # ------------------------------------------------
    # EnKF
    # ----

    enkf = EnKF({"Ensemble size": 12,
                 "Cycling" : {"Time origin" : '2021-01-06T00:00:00',
                              "First date"  : '2021-01-07T00:00:00',
                              "Assimilation length" : 'PT2H',
                              "Analysis length" : 'PT1H',
                              "Forecast length" : 'PT3H',
                              "Balance length" : 'PT30M'},
                #  "Analysis anomalies update method" : 'DEnKF', # cf the tools/da_dapper.py documentation
                #  "Analysis anomalies inflation factor" : 1.75,
                #  "Analysis anomalies update method" : 'Sqrt svd', # OK | cf the tools/da_dapper.py documentation
                #  "Analysis anomalies update method" : 'Sqrt', # OK | d'après les if, equivalent a sqrt svd ici   # cf the tools/da_dapper.py documentation
                #  "Analysis anomalies update method" : 'Sqrt explicit', # OK | cf the tools/da_dapper.py documentation
                #  "Analysis anomalies update method" : 'Sqrt sS', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies update method" : 'Sqrt eig', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies inflation factor" : None,
                 "Background anomalies from" : 'analysis',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Channel',
                 "Ensemble analysis" : True,
                 "Extra mean background" : run_extra_mean_background,   # if True, run an extra background with the mean parameters member
                 "Extra mean analysis" : True,
                 "Analysis output frequency" : 900.,
                 "Forecast output frequency" : 1800.,
                 "Verbosity": 'TERSE'})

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
                                      'misfit threshold': 8.}}})

    # ------------------------------------------------
    # Model
    # -----

    if run_background or run_analysis or run_forecast:
        # Study instanciation settings for all kinds of runs
        settings = {'cas file': os.path.join('.', 'T2DCAS'),
                    'mpi procs': 2,
                    'rst file': 'restart_2dr.slf',
                    'res file': 'sortie_2dr.slf',
                    'user procedure': None,
                    'workdir prefix': os.path.join('workspace', 'Channel_Enkf')}

    # ------------------------------------------------
    # Control and its perturbations
    # -----------------------------

    if run_background or run_analysis or run_forecast:
        pert_config = Channel()
        ctrl = Control({'initial background': [30.589],
                        'perturbations configuration': pert_config,
                        'perturbations mapper': pert_config.static_ks,
                        'perturbations law': ['Uniform'],
                        'perturbations sigma': [5.],
                        'perturbations anomalies file': os.path.join('.','ensemble_anomalies_{}_members.npy'.format(enkf.ens_size))})

    # ------------------------------------------------
    # Observations
    # ------------

    if run_background or run_analysis:
        if generate_synthetic_obs:
            # Observation frequency
            obs_freq = 900.

            # Observation network
            pos = {'pos':[( 500. , 50. ),
                          (1500. , 50. ),
                          (2500. , 50. ),
                          (3500. , 50. ),
                          (4500. , 50. )],
                   'id':['500 mt','1500 mt', '2500 mt', '3500 mt',  '4500 mt'],
                   'flag':['valid','assim','valid','assim','valid']}
            in_obs = EnsObs({'H': {},
                             'Z': {}})

            # Time reference
            in_obs['Properties']={'time origin': assim_win.time_origin.isoformat()}
            t = assim_win.run_time_range[0]
            while t <= assim_win.run_time_range[1]:
                in_obs['H'][t] = copy.deepcopy(pos)
                t += obs_freq
        else:
            in_obs=EnsObs.load(os.path.join('.','synthetic_obs_win{}.pkl'.format(assim_win.cycle)))

    # ================================================================================== #

    if run_background or run_analysis:
        # Select observations in window and deactivate assimilation in the spinup interval
        obs = enkf.select_obs_in_win(in_obs)

    if run_background or run_analysis or run_forecast:
        # Study instance
        study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
        master_proc = study.master
    else:
        master_proc = MPI.COMM_WORLD.rank == 0

    if master_proc:
        print("\nEnKF assimilation window {} at {}\n ".format(enkf.assim_win.cycle,
                                                         enkf.assim_win.current_date.isoformat()))

    if run_background:
        # Generate sample perturbations only on master
        bkg_pert = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            bkg_pert = enkf.perturbed_control(ctrl)

    if run_background and generate_synthetic_obs:
        true_param = []  # Prepared empty on other processors (could be set to None)
        if study.master:
            # Choose the "True parameters" for the nature run
            true_param_wins = [[35.],[35.],[35.],[37.],[40.]]
            true_param = np.array(true_param_wins[curr_win % len(true_param_wins)],dtype=np.float64)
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
            obs = enkf.assign_osse_obs(study.Hx,osse_noise=0.02)

    if run_background:
        # Ensemble run with a list of perturbations
        if study.master:
            startti = time.time()

        settings = enkf.background_run_settings()
        study.ensemble_run(settings, bkg_pert, ctrl.pert_mapper, obs=obs)

        if study.master:
            print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
            bkg_ens_obs = copy.deepcopy(enkf.save_background_obs(study.Hx)) # QBS - DEBUG
            bkg_ens_obs.summary('Ensemble obs', shapes=False)
        if enkf.extra_mean_background:
            settings = enkf.extra_mean_background_run_settings()
            bkg_mean_pert = [] # Prepared empty on other processors (could be set to None)
            if study.master:
                print("Running an extra background with mean parameters")
                bkg_mean_pert = enkf.perturbed_control(ctrl,mean_background=True)
            study.single_run(settings, bkg_mean_pert, ctrl.pert_mapper, obs=obs)
            if study.master:
                bkg_mean_obs = copy.deepcopy(enkf.save_background_obs(study.Hx, bkg_mean=True))

    else:
        # Load a previously computed ensemble
        bkg_ens_obs = {}
        if master_proc:
            resdir = os.path.join(enkf.top_resdir,'bkg_'+assim_win.tstamp)
            ensstr = '{:05d}_{:05d}'.format(0,enkf.ens_size - 1)
            bkg_ens_obs = EnsObs.load(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))
            # QBS - extra_mean_background
            if enkf.extra_mean_background:
                bkg_mean_obs = EnsObs.load(os.path.join(resdir,'bkg_mean_obs.pkl'))
            if run_analysis:
                obs.values_from(bkg_ens_obs)

    # EnKf
    if master_proc:
        if run_background and generate_synthetic_obs:
            print('True parameters\n', true_param)
            if enkf.verbose:
                print('True obs\n',obs.flatten('Hx',flag='assim'))
            print('')

    if master_proc:
        # QBS - extra_mean_background
        # If required replace the mean quantities by the results of the extra background run
        if enkf.extra_mean_background:
            bkg_ens_obs = enkf.set_mean_quantities(bkg_ens_obs,bkg_mean_obs)
        # Update the obs rms if prescribed and discard observations if required
        bkg_ens_obs = enkf.set_obs_err(bkg_ens_obs,obs_err)
        # Compute the analysis
        xa = enkf.enkf_analysis(bkg_ens_obs,ctrl)

    if run_analysis:
        if study.master:
            # Inherit the observation flags from the ensemble run with discarded observations
            obs.flags_from(bkg_ens_obs)

        settings = enkf.analysis_run_settings()
        ana_param = []
        if study.master:
            startti = time.time()

        if enkf.ensemble_analysis:
            if study.master:
                ana_param = xa
            study.ensemble_run(settings, ana_param, ctrl.pert_mapper, obs=obs)
            if study.master:
                ana_obs = copy.deepcopy(enkf.save_analysis_obs(study.Hx))
            if enkf.extra_mean_analysis:
                if study.master:
                    print("Running an extra analysis with mean parameters")
                    ana_param = xa.mean(axis=0)
                study.single_run(settings, ana_param, ctrl.pert_mapper, obs=obs)
                if study.master:
                    _ = enkf.save_analysis_obs(study.Hx, ana_mean = True)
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

    if run_forecast:
        settings = enkf.forecast_run_settings()
        fct_param = []
        if study.master:
            startti = time.time()

        if enkf.ensemble_analysis:
            if study.master:
                fct_param = xa
            study.ensemble_run(settings, fct_param, ctrl.pert_mapper)
        else:
            if study.master:
                fct_param = xa.mean(axis=0)
            study.single_run(settings, fct_param, ctrl.pert_mapper)

        if study.master:
            print("Forecast run took {:.3f} sec.".format(time.time() - startti))
            print("\nCompleted Forecast Run for window {}\n".format(curr_win),flush=True)

    if run_background or run_analysis or run_forecast:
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
