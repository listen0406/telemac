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

def main_script(curr_win):
    """
    Drives an offline EnKF by executing the ensemble runs per subsets
    Every step could be executed independently
    @param curr win (int or date) current window identifier
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook
    master_proc = MPI.COMM_WORLD.rank == 0

    # -----------------------------------------------------------------------
    
    # Settings
    ens_size = 12    # Size of the overall ensemble
    subset_size = 6  # Size of every subset
    
    # Background ensemble run per independent subsets
    first_member = 0
    while first_member <= ens_size - 1:
        subens_size = min(subset_size, ens_size - first_member)
        resdir = enkf_bkg_subset(curr_win,ens_size,first_member,subens_size)
        first_member += subens_size

    # Ensemble output recombined by concatenation
    if master_proc:
        first_member = 0
        while first_member <= ens_size - 1:
            subens_size = min(subset_size, ens_size - first_member)
            ensstr = '{:05d}_{:05d}'.format(first_member,first_member + subens_size - 1)
            if first_member == 0:
                bkg_ens_obs = EnsObs.load(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))
            else:
                bkg_ens_obs.concatenate(EnsObs.load(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl')))
            first_member += subens_size
        ensstr = '{:05d}_{:05d}'.format(0, ens_size - 1)
        bkg_ens_obs.save(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))
        bkg_ens_obs.export(os.path.join(resdir,'bkg_obs_'+ensstr+'.geojson'))
    
    # Offline EnKF analysis
    enkf_analysis(curr_win,ens_size)
    
    MPI.COMM_WORLD.Barrier()
    
    # Analysis ensemble run per independent subsets
    first_member = 0
    while first_member <= ens_size - 1:
        subens_size = min(subset_size, ens_size - first_member)
        resdir = enkf_ana_subset(curr_win,ens_size,first_member,subens_size)
        first_member += subens_size
        
    # Ensemble output recombined by concatenation
    if master_proc:
        first_member = 0
        while first_member <= ens_size - 1:
            subens_size = min(subset_size, ens_size - first_member)
            ensstr = '{:05d}_{:05d}'.format(first_member,first_member + subens_size - 1)
            if first_member == 0:
                ana_ens_obs = EnsObs.load(os.path.join(resdir,'ana_obs_'+ensstr+'.pkl'))
            else:
                ana_ens_obs.concatenate(EnsObs.load(os.path.join(resdir,'ana_obs_'+ensstr+'.pkl')))
            first_member += subens_size
        ensstr = '{:05d}_{:05d}'.format(0, ens_size - 1)
        ana_ens_obs.save(os.path.join(resdir,'ana_obs_'+ensstr+'.pkl'))
        ana_ens_obs.export(os.path.join(resdir,'ana_obs_'+ensstr+'.geojson'))
    
    # Forecast ensemble run per independent subsets
    first_member = 0
    while first_member <= ens_size - 1:
        subens_size = min(subset_size, ens_size - first_member)
        resdir = enkf_fct_subset(curr_win,ens_size,first_member,subens_size)
        first_member += subens_size
    
def enkf_bkg_subset(curr_win=0,ens_size=12,first_member=0,subens_size=0):
    """
    Run a subset of a background ensemble run on a given assimilation window
    @param curr win (int or date) current window identifier
    @param first_member (int) first member of the ensemble current range
    @param subens_size (int) size of the ensemble current range
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # ================================================================================== #
    # USER SETTINGS

    # ------------------------------------------------
    # EnKF
    # ----
        
    enkf = EnKF({"Ensemble size": ens_size,
                 "Cycling" : {"Time origin" : '2021-01-06T00:00:00',
                              "First date"  : '2021-01-07T00:00:00',
                              "Assimilation length" : 'PT2H',
                              "Analysis length" : 'PT1H',
                              "Forecast length" : 'PT3H',
                              "Balance length" : 'PT30M'},
                 "Analysis anomalies update method" : 'DEnKF', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies inflation factor" : 1.75,
                 "Background anomalies from" : 'file',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 #Irrelevant "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Channel_offline',
                 #Default "Ensemble analysis" : True,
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
    # Model
    # -----
   
    settings = {'cas file': os.path.join('.', 'T2DCAS'),
                'mpi procs': 2,
                'res file': 'sortie_2dr.slf',
                'user procedure': None,
                'workdir prefix': os.path.join('workspace', 'Channel_Enkf')}

    # ------------------------------------------------
    # Control and its perturbations
    # -----------------------------
   
    pert_config = Channel()
    ctrl = Control({'initial background': [30.589],
                    'perturbations configuration': pert_config,
                    'perturbations mapper': pert_config.static_ks,
                    'perturbations anomalies file': os.path.join('.','ensemble_anomalies_{}_members.npy'.format(enkf.ens_size))})
        
    # ------------------------------------------------
    # Observations
    # ------------

    in_obs=EnsObs.load(os.path.join('.','synthetic_obs_win{}.pkl'.format(assim_win.cycle)))
        
    # ================================================================================== #

    obs = enkf.select_obs_in_win(in_obs)
        
    # Study instance
    study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
    master_proc = study.master

    if master_proc:
        print("\nEnKF bkg on assimilation window {} at {}\n ".format(enkf.assim_win.cycle,
                                                                     enkf.assim_win.current_date.isoformat()))

    if subens_size == 0:
        subens_size = enkf.ens_size

    # Generate sample perturbations only on master
    ens_pert = []  # Prepared empty on other processors (could be set to None)
    if study.master:
        ens_pert = enkf.perturbed_control(ctrl,first_member=first_member,subens_size=subens_size)

    # Ensemble run with a list of perturbations
    if study.master:
        startti = time.time()
            
    settings = enkf.background_run_settings(first_member=first_member)
    study.ensemble_run(settings, ens_pert, ctrl.pert_mapper, obs=obs)
        
    if study.master:
        print("Ensemble run took {:.3f} sec.".format(time.time() - startti))
        bkg_ens_obs = enkf.save_background_obs(study.Hx,first_member=first_member,subens_size=subens_size)
        bkg_ens_obs.summary('Ensemble obs', shapes=False)

    del study
    return os.path.abspath(settings['results dir'])

    # ================================================================================== #

def enkf_analysis(curr_win=0,ens_size=12):
    """
    Run a single EnKF window with T2D
    @param curr win (int or date) current window identifier
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # ================================================================================== #
    # USER SETTINGS
    # ------------------------------------------------
    
    # ------------------------------------------------
    # EnKF
    # ----
        
    enkf = EnKF({"Ensemble size": ens_size,
                 "Cycling" : {"Time origin" : '2021-01-06T00:00:00',
                              "First date"  : '2021-01-07T00:00:00',
                              "Assimilation length" : 'PT2H',
                              "Analysis length" : 'PT1H',
                              "Forecast length" : 'PT3H',
                              "Balance length" : 'PT30M'},
                 "Analysis anomalies update method" : 'DEnKF', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies inflation factor" : 1.75,
                 "Background anomalies from" : 'file',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 #Irrelevant "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Channel_offline',
                 #Default "Ensemble analysis" : True,
                 "Analysis output frequency" : 900.,
                 "Forecast output frequency" : 1800.,
                 "Verbosity": 'TERSE'})

    # ------------------------------------------------
    # Observation error (compulsory in case of nature run)
    # -----------------

    obs_err = ObsErr({'in situ':{'H':{'kind': 'proportional',
                                      'coeff': 0.05,
                                      'fixed min': 0.01,
                                      'misfit threshold': 8.}}})
    
    # ------------------------------------------------
    # Cycling
    # -------

    if isinstance(curr_win, int):
        assim_win = enkf.window_at_cycle(curr_win)
    else:
        assim_win = enkf.window_at_date(curr_win)

    # ================================================================================== #

    if MPI.COMM_WORLD.rank == 0:
        resdir = os.path.join(enkf.top_resdir,'bkg_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(0,enkf.ens_size - 1)
        # Load a previously computed ensemble
        bkg_ens_obs = EnsObs.load(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))

        # Update the obs rms if prescribed and discard observations if required
        bkg_ens_obs = enkf.set_obs_err(bkg_ens_obs,obs_err)
        # Compute the analysis
        xa = enkf.enkf_analysis(bkg_ens_obs)

    # ================================================================================== #

def enkf_ana_subset(curr_win=0,ens_size=12,first_member=0,subens_size=0):
    """
    Run a subset of a background ensemble run on a given assimilation window
    @param curr win (int or date) current window identifier
    @param first_member (int) first member of the ensemble current range
    @param subens_size (int) size of the ensemble current range
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # ================================================================================== #
    # USER SETTINGS

    # ------------------------------------------------
    # EnKF
    # ----
        
    enkf = EnKF({"Ensemble size": ens_size,
                 "Cycling" : {"Time origin" : '2021-01-06T00:00:00',
                              "First date"  : '2021-01-07T00:00:00',
                              "Assimilation length" : 'PT2H',
                              "Analysis length" : 'PT1H',
                              "Forecast length" : 'PT3H',
                              "Balance length" : 'PT30M'},
                 "Analysis anomalies update method" : 'DEnKF', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies inflation factor" : 1.75,
                 "Background anomalies from" : 'file',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 #Irrelevant "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Channel_offline',
                 #Default "Ensemble analysis" : True,
                 "Analysis output frequency" : 900.,
                 "Forecast output frequency" : 1800.,
                 "Verbosity": 'TERSE'})
    
    # ------------------------------------------------
    # Model
    # -----
   
    settings = {'cas file': os.path.join('.', 'T2DCAS'),
                'mpi procs': 2,
                'res file': 'sortie_2dr.slf',
                'user procedure': None,
                'workdir prefix': os.path.join('workspace', 'Channel_Enkf')}

    # ------------------------------------------------
    # Control and its perturbations
    # -----------------------------
   
    pert_config = Channel()
    ctrl = Control({'initial background': [30.589],
                    'perturbations configuration': pert_config,
                    'perturbations mapper': pert_config.static_ks,
                    'perturbations anomalies file': os.path.join('.','ensemble_anomalies_{}_members.npy'.format(enkf.ens_size))})
        
    # ------------------------------------------------
    # Cycling
    # -------

    if isinstance(curr_win, int):
        assim_win = enkf.window_at_cycle(curr_win)
    else:
        assim_win = enkf.window_at_date(curr_win)

    # ------------------------------------------------
    # Observations
    # ------------

    in_obs=EnsObs.load(os.path.join('.','synthetic_obs_win{}.pkl'.format(assim_win.cycle)))
    resdir = os.path.join(enkf.top_resdir,'bkg_'+assim_win.tstamp)
    ensstr = '{:05d}_{:05d}'.format(0,enkf.ens_size - 1)
    # Load a previously computed ensemble
    bkg_ens_obs = EnsObs.load(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))
        
    # ================================================================================== #

    obs = enkf.select_obs_in_win(in_obs)
    # Inherit the observation flags from the ensemble run with discarded observations
    obs.flags_from(bkg_ens_obs)
       
    # Study instance
    study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
    master_proc = study.master

    if master_proc:
        print("\nEnKF ana on assimilation window {} at {}\n ".format(enkf.assim_win.cycle,
                                                                     enkf.assim_win.current_date.isoformat()))

    if subens_size == 0:
        subens_size = enkf.ens_size

    if study.master:
        # Inherit the observation flags from the ensemble run with discarded observations
        obs.flags_from(bkg_ens_obs)
        
    settings = enkf.analysis_run_settings(first_member=first_member)
    ana_param = []
    if study.master:
        ana_param = enkf.analysis_control(ctrl,first_member=first_member,subens_size=subens_size)

    if study.master:
        startti = time.time()
        
    study.ensemble_run(settings, ana_param, ctrl.pert_mapper, obs=obs)
    if study.master:
        ana_obs = enkf.save_analysis_obs(study.Hx,first_member=first_member,subens_size=subens_size)

    if study.master:
        print("Analysis run took {:.3f} sec.".format(time.time() - startti))
        ana_obs.summary('Analysis', shapes=False, minmax=False)

    del study
    return os.path.abspath(settings['results dir'])
        
    # ================================================================================== #
        
def enkf_fct_subset(curr_win=0,ens_size=12,first_member=0,subens_size=0):
    """
    Run a subset of a background ensemble run on a given assimilation window
    @param curr win (int or date) current window identifier
    @param first_member (int) first member of the ensemble current range
    @param subens_size (int) size of the ensemble current range
    """
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # ================================================================================== #
    # USER SETTINGS

    # ------------------------------------------------
    # EnKF
    # ----
        
    enkf = EnKF({"Ensemble size": ens_size,
                 "Cycling" : {"Time origin" : '2021-01-06T00:00:00',
                              "First date"  : '2021-01-07T00:00:00',
                              "Assimilation length" : 'PT2H',
                              "Analysis length" : 'PT1H',
                              "Forecast length" : 'PT3H',
                              "Balance length" : 'PT30M'},
                 "Analysis anomalies update method" : 'DEnKF', # cf the tools/da_dapper.py documentation
                 "Analysis anomalies inflation factor" : 1.75,
                 "Background anomalies from" : 'file',
                 #Irrelevant "Fraction of analysis anomalies in background" : 1.0,
                 #Irrelevant "Random seed prescribed" : 'every window',
                 "Results directory" : 'res_Channel_offline',
                 #Default "Ensemble analysis" : True,
                 "Analysis output frequency" : 900.,
                 "Forecast output frequency" : 1800.,
                 "Verbosity": 'TERSE'})
    
    # ------------------------------------------------
    # Model
    # -----
   
    settings = {'cas file': os.path.join('.', 'T2DCAS'),
                'mpi procs': 2,
                'res file': 'sortie_2dr.slf',
                'user procedure': None,
                'workdir prefix': os.path.join('workspace', 'Channel_Enkf')}

    # ------------------------------------------------
    # Control and its perturbations
    # -----------------------------
   
    pert_config = Channel()
    ctrl = Control({'initial background': [30.589],
                    'perturbations configuration': pert_config,
                    'perturbations mapper': pert_config.static_ks,
                    'perturbations anomalies file': os.path.join('.','ensemble_anomalies_{}_members.npy'.format(enkf.ens_size))})
        
    # ------------------------------------------------
    # Cycling
    # -------

    if isinstance(curr_win, int):
        assim_win = enkf.window_at_cycle(curr_win)
    else:
        assim_win = enkf.window_at_date(curr_win)

    # ================================================================================== #

    # Study instance
    study = Telemac2DStudy(settings, comm=MPI.COMM_WORLD, log_lvl=enkf.verbosity)
    master_proc = study.master

    if master_proc:
        print("\nEnKF fct on assimilation window {} at {}\n ".format(enkf.assim_win.cycle,
                                                                     enkf.assim_win.current_date.isoformat()))

    if subens_size == 0:
        subens_size = enkf.ens_size

    settings = enkf.forecast_run_settings(first_member=first_member)
    fct_param = []
    if study.master:
        fct_param = enkf.analysis_control(ctrl,first_member=first_member,subens_size=subens_size)

    if study.master:
        startti = time.time()

    study.ensemble_run(settings, fct_param, ctrl.pert_mapper)

    if study.master:
        print("Forecast run took {:.3f} sec.".format(time.time() - startti))

    del study
    return os.path.abspath(settings['results dir'])

    # ================================================================================== #
        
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
        main_script(curr_win)
