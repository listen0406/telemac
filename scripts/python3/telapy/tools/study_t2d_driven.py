# coding: utf-8
"""
Telemac2D classes for perturbed and assimilation parallel runs
==============================================================
"""
import sys
import logging
import shutil

from ctypes import cdll
from mpi4py import MPI
from copy import deepcopy
import os
import glob
import time
import datetime
import isodate

import numpy as np
from math import gcd

import matplotlib

matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.tri as mtri

from telapy.api.t2d import Telemac2d
from telapy.tools.driven_utils import shell_cmd
from telapy.tools.ensemble_utils import EnsFields, EnsObs
from telapy.tools.parse_threshold import parse_threshold, detect_threshold
from execution.telemac_cas import TelemacCas
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot2d import *

# QBS | START
# CHAN-VESE IMPLEMENTATION
import itertools
from shapely import geometry, ops, affinity
from AssimDiags.calc_chanvese_lib_phd import \
    calc_discrepancy,\
    points_within_poly, delineation_res2d_bounds,\
    get_linestring_from_contour,\
    calc_functional
import gc
# QBS | END

class Telemac2DStudy(object):
    """
    Class for handling ensemble or assimilation runs based on
    a possibly parallel Telemac2D model.
    Ensemble members can run simultaneously by batches.
    """

    logger = logging.getLogger('Telemac2DStudy')

    def __init__(self,
                 settings_dict,
                 comm=MPI.COMM_SELF,
                 log_lvl='CRITICAL'):
        """
        Constructor of the class.

        @param settings_dict (dict)   dictionary with case defining settings
        @param comm          (mpi4py) overall communicator for the ensemble of resources
        @param log_lvl       (str)    log_level

        Settings dict entries:
        - 'cas file'       : full path of the telemac2d steering file
                             [default 'T2DCAS' in current directory]
        - 'mpi procs'      : number of processors for each telemac instance
                             [default the number of physical cores of a computing node]
        - 'mpi align'      : optimal mpi placement alignment (use hwloc wording machine, numa, socket, L3Cache
                             [default machine]
        - 'mpi adjust'     : toggle on or off the automatic adjustment of the number of MPI processes
                             [default True, the number of processes is adjusted]
        - 'res file'       : name of the members selafin result file (only the basename is relevant)
                             [default 't2d_study.slf']
        - 'rst file'       : if provided, toggle the full precision restart output in the provided filename
                             if equal to res file, the full precision restart is deactivated
                             [default None = use selafin result file for restarting]
        - 'user procedure' : python procedure applied to a t2d instance before every timestep
                             [default None = no user action]
        - 'user file'      : full path of the user fortran file
                             [default None = no user fortran file]
        - 'user lib'       : full path of the dyn. library containing the compiled fotran file
                             If not present it will be created, if needed it will be updated
                             [default 'libuser_fortran.so' in current directory]
        - 'wet threshold'  : Minimum water height for considering a location wet
                             Could be expressed as a number (in meters) or as a string
                             containing the substring mm, cm, mt, m
                             [default 0.0 mt]
        - 'workdir prefix' : prefix for the working space of each member.
                             Actual working space name is completed by the member rank.
                             [default 't2d_wkdir' giving t2d_wkdir_00000 t2d_wkdir_00001 etc]
        """
        # LOGGING
        self.log_lvl = log_lvl.upper()
        if self.log_lvl == 'INFO' or self.log_lvl == 'TERSE' or self.log_lvl == 'VERBOSE':
            logging.basicConfig(stream=sys.stdout, level=logging.INFO)
        elif self.log_lvl == 'DEBUG':
            logging.basicConfig(level=logging.DEBUG)
        else:
            logging.basicConfig(stream=sys.stdout, level=logging.CRITICAL)

        # Caller directory
        caller_cwd = os.getcwd()

        # SETTINGS
        # Default settings
        self.t2d_casf = 'T2DCAS'
        self.t2d_proc = 0
        self.mpi_adjust = True
        self.mpi_align = 'machine'
        self.t2d_resf = 't2d_study.slf'
        self.t2d_rstf = None
        self.t2d_tune = None
        self.t2d_user = None
        self.t2d_libu = 'libuser_fortran.so'
        self.t2d_wetthr = 0.0
        self.t2d_wdir = 't2d_wkdir'
        # Reformat keys to lowercase single spacing
        settings_dict = {' '.join(k.lower().split()): v for k, v in settings_dict.items()}
        # Make sure all the processes get the settings
        settings_dict = comm.bcast(settings_dict, root=0)
        # Import from dictionary and check
        if 'cas file' in settings_dict:
            self.t2d_casf = settings_dict['cas file']
        self.t2d_casf = os.path.realpath(self.t2d_casf)
        if not os.path.isfile(self.t2d_casf):
            raise Exception("\nMISSING CAS FILE {}\n"
                            "EXECUTION STOPS.\n".format(self.t2d_casf))
        if 'mpi procs' in settings_dict:
            self.t2d_proc = settings_dict['mpi procs']
        if 'mpi adjust' in settings_dict:
            self.mpi_adjust = settings_dict['mpi adjust']
        if 'mpi align' in settings_dict:
            self.mpi_align = settings_dict['mpi align']
        if 'res file' in settings_dict:
            self.t2d_resf = os.path.basename(settings_dict['res file'])
        if 'rst file' in settings_dict:
            self.t2d_rstf = os.path.basename(settings_dict['rst file'])
            if self.t2d_rstf == self.t2d_resf:
                self.t2d_rstf = None
        if 'user procedure' in settings_dict:
            self.t2d_tune = settings_dict['user procedure']
            if settings_dict['user procedure'] == 'None':
                self.t2d_tune = None
        if 'user file' in settings_dict:
            self.t2d_user = settings_dict['user file']
            if settings_dict['user file'] == 'None':
                self.t2d_user = None
        if self.t2d_user is not None:
            self.t2d_user = os.path.realpath(self.t2d_user)
            if not os.path.isfile(self.t2d_user):
                self.t2d_user = None
        if 'user lib' in settings_dict:
            self.t2d_libu = settings_dict['user lib']
        if self.t2d_libu is not None:
            self.t2d_libu = os.path.realpath(self.t2d_libu)
        if 'wet threshold' in settings_dict:
            self.t2d_wetthr = parse_threshold(settings_dict['wet threshold'])
        if 'workdir prefix' in settings_dict:
            self.t2d_wdir = settings_dict['workdir prefix']

        # PARALLEL SETUP
        self.parallel_setup(comm)

        # WORKSPACE AND INPUT SETS
        # Workspace creation (one per simultaneous instance)
        self.t2d_wksp = os.path.realpath(self.t2d_wdir + '_' + str(self.t2d_inst).zfill(5))
        if self.t2d_mast:
            if os.path.exists(self.t2d_wksp):
                shutil.rmtree(self.t2d_wksp)
            os.makedirs(self.t2d_wksp)
        # All the processors enter at once in the private work directory
        self.wcomm.Barrier()
        os.chdir(self.t2d_wksp)
        # Creation of input files and basic preload
        self.setup_t2d()
        if self.t2d_mast:
            self.logger.debug(' Instance {} on proc {} (world rank {}) in {}'.format(self.t2d_inst,
                                                                                     self.nname,
                                                                                     self.wrank,
                                                                                     os.path.basename(self.t2d_wksp)))
        self.wcomm.Barrier()

        # Back to caller directory
        os.chdir(caller_cwd)

    def __del__(self):
        """
        Final cleaning of MPI communicators
        """
        self.t2d_comm.Free()
        self.wcomm.Free()

    def parallel_setup(self, comm):
        """
        Create the parallel environment for running simultaneous
        parallel instances of t2d
        """

        # Store the reference overall communicator and its features
        # Prefix w as in world
        self.wcomm = comm.Dup()
        self.wsize = self.wcomm.Get_size()
        self.wrank = self.wcomm.Get_rank()
        self.wmast = self.wrank == 0
        if self.wmast:
            self.logger.info(' Defining t2d instances from ' +
                             os.path.basename(self.t2d_casf))

        # Detect the configuration of the computational nodes
        # recruted in the overall communicator (no need of storage)
        # Prefix n as in node
        self.nname = MPI.Get_processor_name()  # Stored for debug logs
        ncomm = self.wcomm.Split_type(MPI.COMM_TYPE_SHARED)
        nodesize = ncomm.Get_size()

        # Processes per t2d_instance (defaulting to a full node)
        ncsize = nodesize
        if self.t2d_proc > 0:
            ncsize = self.t2d_proc

        if self.mpi_adjust:
            # Detect the number of physical cores per placement alignment.
            # Default to node in case of error
            nsize = -1
            has_hwloc = False
            try:
                cmd = 'hwloc-calc '+self.mpi_align.strip()+':0 --number-of core 2>&1 > /dev/null'
                cpl, err = shell_cmd(cmd)
                if err == 0:
                    has_hwloc = True
            except:
                has_hwloc = False
            if has_hwloc:
                cmd = 'hwloc-calc '+self.mpi_align.strip()+':0 --number-of core'
                cpl, err = shell_cmd(cmd)
                if err == 0:
                    nsize = int(cpl)
            if nsize == -1:
                nsize = nodesize
            # Match the node architecture and the user requirements
            if ncsize > self.wsize:
                if self.wmast:
                    self.logger.info(' Lowering nr of t2d processes to nr of cores')
                ncsize = self.wsize
            self.t2d_size = ncsize
            if ncsize > nsize and ncsize % nsize != 0:
                if self.wmast:
                    self.logger.info(' Rounding nr of t2d processes to a multiple of the nr of cores')
                self.t2d_size = ncsize // nsize * nsize
            if ncsize < nsize and nsize % ncsize != 0:
                if self.wmast:
                    self.logger.info(' Rounding nr of t2d processes to a factor of the nr of cores')
                for self.t2d_size in range(ncsize, 1, -1):
                    if nsize % self.t2d_size == 0:
                        break
        else:
            # Match the node architecture and the user requirements
            if ncsize > self.wsize:
                raise Exception('ERROR: Number of t2d processes per instance larger that total number of resources')
            self.t2d_size = ncsize

        self.par_inst = self.wsize // self.t2d_size
        if self.wmast:
            if self.mpi_adjust:
                if nsize != nodesize:
                    self.logger.info(' Number of processes per {} is {}'.format(self.mpi_align, nsize))
                else:
                    self.logger.info(' Number of processes per node is {}'.format(nodesize))
            self.logger.info(' Number of t2d processes per instance is {}'.format(self.t2d_size))
            self.logger.info(' Number of simultaneous t2d instances is {}'.format(self.par_inst))

        self.wcomm.Barrier()

        # Instance communicator: par_inst simultaneous instances
        # t2d_inst point to a single instance with private t2d_comm mpi comm
        self.t2d_inst = self.wrank // self.t2d_size
        self.t2d_comm = self.wcomm.Split(self.t2d_inst)
        self.t2d_instcomm = []
        for i in range(self.par_inst):
            flag = 1 if self.t2d_inst <= i else 0
            self.t2d_instcomm.append(self.wcomm.Split(flag))
        self.t2d_activecomm = self.wcomm
        self.t2d_rank = self.t2d_comm.Get_rank()
        self.t2d_mast = self.t2d_rank == 0  # master of a single instance
        self.t2d_mcom = self.wcomm.Split(0 if self.t2d_mast else MPI.UNDEFINED,
                                         key=self.wrank)  # comm among t2d_mast's

    def broadcast(self, x, root=0):
        """
        Broadcast a value from the world master to all procs in the global communicator
        """
        x = self.wcomm.bcast(x,root=root)
        return x

    def setup_t2d(self):
        """
        Setup the input files for each private instance.
        Pretreat the cas file to adjust path
           but for the result file, delaeyed to the run phase.
        Recover the mesh triangulation from the geometry file
           for later use in interpolations
        """

        # Bring files to workspace and impose standard naming
        if self.t2d_mast:
            filecas = os.path.join(self.t2d_wksp, 'T2DCAS')
            shutil.copy2(self.t2d_casf, filecas)

            root_dir = os.path.expandvars('$HOMETEL')
            dico_file = os.path.join(root_dir, 'sources', 'telemac2d', 'telemac2d.dico')
            cas = TelemacCas(filecas, dico_file, check_files=False)

            shutil.copy2(cas.values['GEOMETRY FILE'], 'T2DGEO')
            for geofile in glob.glob('../PARTEL/T2DGEO*-*'):
                shutil.copy2(geofile, '.')
            cas.set('GEOMETRY FILE', 'T2DGEO')
            shutil.copy2(cas.values['BOUNDARY CONDITIONS FILE'], 'T2DCLI')
            cas.set('BOUNDARY CONDITIONS FILE', 'T2DCLI')
            cas.set('RESULTS FILE', self.t2d_resf)
            if self.t2d_rstf is not None:
                cas.set('RESTART MODE', True)
                cas.set('RESTART FILE', self.t2d_rstf)
                cas.set('RESTART FILE FORMAT', 'SERAFIND')
            else:
                cas.remove('RESTART MODE')
            if 'STAGE-DISCHARGE CURVES FILE' in cas.values.keys():
                shutil.copy2(cas.values['STAGE-DISCHARGE CURVES FILE'], 'T2DMAB')
                cas.set('STAGE-DISCHARGE CURVES FILE', 'T2DMAB')
            if 'LIQUID BOUNDARIES FILE' in cas.values.keys():
                shutil.copy2(cas.values['LIQUID BOUNDARIES FILE'], 'T2DIMP')
                cas.set('LIQUID BOUNDARIES FILE', 'T2DIMP')
            if 'PREVIOUS COMPUTATION FILE' in cas.values.keys():
                shutil.copy2(cas.values['PREVIOUS COMPUTATION FILE'], 'T2DPRE')
                cas.set('PREVIOUS COMPUTATION FILE', 'T2DPRE')
                if self.t2d_rstf is not None:
                    cas.set('PREVIOUS COMPUTATION FILE FORMAT', 'SERAFIND')
            if 'SOURCES FILE' in cas.values.keys():
                shutil.copy2(cas.values['SOURCES FILE'], 'T2DVEF')
                cas.set('SOURCES FILE', 'T2DVEF')
            if 'SECTIONS INPUT FILE' in cas.values.keys():
                shutil.copy2(cas.values['SECTIONS INPUT FILE'], 'T2DSEC')
                cas.set('SECTIONS INPUT FILE', 'T2DSEC')
            if 'WEIRS DATA FILE' in cas.values.keys():
                shutil.copy2(cas.values['WEIRS DATA FILE'], 'T2DSEU')
                cas.set('WEIRS DATA FILE', 'T2DSEU')
            if 'CULVERTS DATA FILE' in cas.values.keys():
                shutil.copy2(cas.values['CULVERTS DATA FILE'], 'T2DBUS')
                cas.set('CULVERTS DATA FILE', 'T2DBUS')

            cas.write(filecas)
        self.wcomm.Barrier()

        # Prepare the mesh triangulation storage and bottom elevation
        self.t2d_mtri = None
        self.t2d_zref = None

        # Exchange buffers for results recollection
        if self.t2d_mast:
            self.obs_gath = {}
            self.fld_gath = {}
        else:  # Default empty assignments on non master processes
            self.obs_gath = None
            self.fld_gath = None

        # Default run mode is for ensembles
        self.sgl_run = False
        self.first_batch = False

    def ensemble_run(self,
                     settings,
                     ens_pert=None,
                     pert_mapper=None,
                     fields=None,
                     obs=None):
        """
        Perform an ensemble run by splitting it on simultaneous instances
        @param settings    (dict) settings dictionary
        @param ens_pert    (list) list of perturbations. Its len defines the ensemble size
        @param pert_mapper (func) mapper for applying the perturbations
        @param fields      (dict) fields of interest at given times and settings for plots
        @param obs         (dict) location of the observations

        Settings dict entries:
        - 'results dir' : path of the results and plot directory
                          [default 'results']
        - 'results prefix' : prefix of the directory for the results of each member
                             Actual directory name is completed by the member rank.
                             [default is empty using just the rank (zero padded on 5 digits)]
        - 'restart dir' : path of the restart selafin files. If missing or set to None
                          the .cas file setting is respected.
                          [default None i.e. use .cas settings]
        - 'single restart' : If True, a single restart file is taken in 'results dir' for all
                             members. If False, the actual directory is completed with a member
                             subdirectory as for the results.
                             [default False i.e. one restart subdirectory per member]
        - 'first member' : global numbering of the first member in this run counting from 0
                           [default 0]
        - 'restart time' : timestamp in sec. of the input restart record in the restart file
                           [default last record of the input restart file]
        - 'slf as fields' : output selafin records at the times of the fields of interest
                            takes priority on the frequency and the timelist
                            [default False i.e. use freq]
        - 'slf freq' : frequency for selafin output
                       [default use freq from the .cas]
        - 'slf timelist' : add specific output times (as isodates or in sec. since the 'slf origin')
                           to the output at freq.
                           [default None]
        - 'slf origin' : only applies to numeric values in 'slf timelist'
                         can be 'absolute'   i.e. times are taken as they are
                                'model'      i.e. times are relative to the beginning of
                                                  the simulation [the default]
                                int or float i.e. times are shifted of the given amount
                                                  of seconds
        - 'slf initial' : boolean to store the initial state in the selafin output
                          [default True]
        - 'slf final'   : boolean to store the final state in the selafin output if it is not in the list
                          [default True]
        - 'rst freq' : frequency for restart output fields
                       [default use 'RESTART FILE PRINTOUT PERIOD' from the .cas if defined else None]
        - 'rst timelist' : add specific output restart times (as isodates or in sec. since the 'rst origin')
                           to the restart output at rst freq.
                           [default None]
        - 'rst origin' : only applies to numeric values in 'rst timelist'
                         can be 'absolute'   i.e. times are taken as they are
                                'model'      i.e. times are relative to the beginning of
                                                  the simulation [the default]
                                int or float i.e. times are shifted of the given amount
                                                  of seconds
        - 'rst final'  : boolean to store the final state in the restart output file if it is not in the list
                         [default True]
        - 'png plots' : overall switch for png plots. Fine tuning in fields dictionary
                        [default False]
        - 'pdf plots' : overall switch for pdf plots. Fine tuning in fields dictionary
                        [default False]


        Fields dict entries:
        - Vars ('H' or 'Z') : one dictionary per variable
        - 'Properties' : an optional dictionary of settings

          Var in fields dict entries:
          - 'timelist' : a list of specific time of interest for stored or plotted fields
          - 'timefreq' : frequency of storage or plot of fields of interest
          - 'initial'  : boolean to store or plot the initial state
          - 'final'    : boolean to store or plot the final state if it is not in the list
          - 'png plots': settings for png plots. If the entry is missing plots are disabled.
          - 'pdf plots': settings for pdf plots. If the entry is missing plots are disabled.

            Plot setting entries:
            - 'plot mesh' : (boolean) toggles the overlay of the mesh [Defaults are False]
            - 'plot mean' : (boolean) toggle the plot of the mean of the ensemble
            - 'plot std'  : (boolean) toggle the plot of the st. dev. of the ensemble
            - 'vmin'      : (float)   fixed colorbar min (for animations)
            - 'vmax'      : (float)   fixed colorbar max (for animations)
            - 'vmin std'  : (float)   fixed colorbar min for std plots (for animations)
            - 'vmax std'  : (float)   fixed colorbar max for std plots (for animations)


          Properties in fields dict entries:
          - 'time origin' : only applies to 'timelist'
                            can be 'absolute'   i.e. times are taken as they are
                                   'model'      i.e. times are relative to the beginning of
                                                     the simulation [the default]
                                   int or float i.e. times are shifted of the given amount
                                                     of seconds

        Obs dict entries:
        - Vars ('H' or 'Z') : one dictionary per variable
        - 'Properties' : an optional dictionary of settings

          Var in obs dict entries:
          - Times (int or float) : one dictionary per observation time

            Time entry in obs.var:
            - 'pos' : list of 2-tuples of spatial coordinates (x, y).
                      In case of averaged observations it indicates a representative location for plotting purposes.
            - 'loc' : list of interpolation positions associated to pos. It has to be a single tuple in case of
                      in situ observations and a list of tuples in case of averaged observations.
                      If no averaged observations are entered, 'loc' is automatically obtained as a copy of 'pos'
            - 'instr' : optional list of instrument identifiers (e.g. 'in situ', 'SWOT') (strings)
                        If missing, defaulting to 'in situ'
            - 'id'  : optional list of observation descriptors (strings)
            - 'flag': optional list of classification of the observation. Can be 'assim' for assimilated observations
                      'valid' for validation only observations, 'discard' for rejected observations.
                      If missing or set to None the observations is considered both 'assim' and 'valid'
            - 'val' : optional list of observation values at positions
            - 'std' : optional list of observation rms at positions
            - 'mod bias' : optional list of estimated model bias at obs position for in situ instr.

          Properties in obs dict entries:
          - 'time origin' : can be 'absolute' or 'event' i.e. times are taken as they are
                                   'model'    or 'run'   i.e. times are relative to the beginning of
                                                              the simulation [the default]
                                   isodate string i.e. times are relative to the given date
                                   int or float i.e. times are shifted of the given amount
                                                     of seconds

        """
        if self.wmast:
            if not isinstance(ens_pert, list):
                self.logger.info(' Ensemble run')
        # BROADCAST OF THE INPUT
        # Settings
        self.t2d_resp = None
        self.t2d_resd = 'results'
        self.t2d_inpd = None
        self.t2d_sglin = self.sgl_run
        # Reformat keys to lowercase single spacing
        settings = {' '.join(k.lower().split()): v for k, v in settings.items()}
        self.settings = self.wcomm.bcast(settings, root=0)
        if 'results prefix' in self.settings:
            self.t2d_resp = self.settings['results prefix']
        if 'results dir' in self.settings:
            self.t2d_resd = self.settings['results dir']
        if 'restart dir' in self.settings:
            self.t2d_inpd = self.settings['restart dir']
        if 'single restart' in self.settings:
            self.t2d_sglin = self.settings['single restart']
        self.t2d_resd = os.path.realpath(self.t2d_resd)
        if self.t2d_inpd:
            self.t2d_inpd = os.path.realpath(self.t2d_inpd)

        # Observations
        self.has_obs = False
        self.has_obs_fields = False
        if self.wmast:
            self.obs = EnsObs()
            self.has_obs = obs is not None and len(obs) > 0
            if self.has_obs:
                for v in EnsObs(obs).vars:
                    for t in obs[v]:
                        if 'val' in obs[v][t]:
                            if not isinstance(obs[v][t]['val'], np.ndarray):
                                obs[v][t]['val'] = np.array(obs[v][t]['val'], dtype=np.float64)
                        if 'tru' in obs[v][t]:
                            if not isinstance(obs[v][t]['tru'], np.ndarray):
                                obs[v][t]['tru'] = np.array(obs[v][t]['tru'], dtype=np.float64)
                        if 'std' in obs[v][t]:
                            if not isinstance(obs[v][t]['std'], np.ndarray):
                                obs[v][t]['std'] = np.array(obs[v][t]['std'], dtype=np.float64)
                        if 'instr' in obs[v][t]:
                            instrs = [' '.join(k.lower().split()) for k in obs[v][t]['instr']]
                            chv_id = [i for i in range(len(obs[v][t]['pos'])) if 'chan' in instrs[i]]
                            if len(chv_id) > 0:
                                if not self.has_obs_fields:
                                    obs_fields = EnsFields()
                                    if 'Properties' in self.obs:
                                        obs_fields['Properties'] = deepcopy(self.obs['Properties'])
                                    else:
                                        obs_fields['Properties'] = {'time origin': 'absolute'}
                                    self.has_obs_fields = True
                                if v.upper()[0] not in obs_fields:
                                    obs_fields[v.upper()[0]] = {'timelist':[]}
                                obs_fields[v.upper()[0]]['timelist'].append(t)

        self.has_obs = self.wcomm.bcast(self.has_obs, root=0)
        self.has_obs_fields = self.wcomm.bcast(self.has_obs_fields, root=0)
        if self.has_obs:
            self.obs_t_init = False
            if self.wmast:
                self.obs = EnsObs(obs)
                if self.sgl_run:
                    prun = {'Run': 'Single'}
                else:
                    prun = {'Run': 'Ensemble'}
                if 'Properties' in self.obs:
                    self.obs['Properties'].update(prun)
                else:
                    self.obs['Properties'] = prun

        # Fields of interest
        self.has_fields = False
        self.treat_fields = False
        if self.wmast:
            self.out_fields = EnsFields()
            self.has_fields = fields is not None and len(fields) > 0
            self.treat_fields = self.has_fields or self.has_obs_fields
        self.has_fields = self.wcomm.bcast(self.has_fields, root=0)
        self.treat_fields = self.wcomm.bcast(self.treat_fields, root=0)
        if self.treat_fields:
            self.fld_t_init = False
            self.in_fields = {}
            if self.wmast:
                if self.has_fields:
                    self.in_fields = EnsFields(fields)
                    if self.has_obs_fields:
                        self.in_fields = self.in_fields.join(obs_fields)
                else:
                    if self.has_obs_fields:
                        self.in_fields = obs_fields
            self.in_fields = self.wcomm.bcast(EnsFields(self.in_fields), root=0)
            if self.wmast:
                if self.sgl_run:
                    self.out_fields['Properties'] = {'Run': 'Single'}
                else:
                    self.out_fields['Properties'] = {'Run': 'Ensemble'}
                for v in self.in_fields.vars:
                    self.out_fields[v] = {}

        # Selafin output
        self.cust_slf = False
        self.slf_tlist = False
        self.slf_as_fld = False
        self.slf_end_only = False
        if 'slf freq' in self.settings:
            self.slf_freq = self.settings['slf freq']
            self.slf_end_only = self.slf_freq <= 0
            self.cust_slf = True
        if 'slf timelist' in self.settings:
            self.slf_tlist = True
            self.cust_slf = True
        if self.has_fields:
            if 'slf as fields' in self.settings:
                self.slf_as_fld = self.settings['slf as fields']
                self.cust_slf = self.cust_slf or self.slf_as_fld
                if self.slf_as_fld:
                    self.slf_freq = 1

        # Restart output
        self.cust_rst = False
        self.rst_tlist = False
        self.rst_end_only = False
        if 'rst freq' in self.settings:
            self.rst_freq = self.settings['rst freq']
            self.rst_end_only = self.rst_freq <= 0
            self.cust_rst = True
        if 'rst timelist' in self.settings:
            self.rst_tlist = True
            self.cust_rst = True

        # Perturbations
        self.unperturbed = True
        if self.wmast:
            self.unperturbed = ens_pert is None or len(ens_pert) <= 0
        self.unperturbed = self.wcomm.bcast(self.unperturbed, root=0)
        if not self.unperturbed:
            self.ens_pert = self.wcomm.bcast(ens_pert, root=0)
            self.ens_size = len(self.ens_pert)
            self.idx_ori = 0
            if not self.sgl_run:
                if 'first member' in self.settings:
                    self.idx_ori = self.settings['first member']
                if self.wmast:
                    self.logger.info(' Members from {} to {}'.format(self.idx_ori,
                                                                     self.idx_ori + self.ens_size - 1))
            self.pert_mapper = pert_mapper

            if self.wmast and self.has_fields:
                self.out_fields['Properties']['Members'] = np.array([s for s in range(self.idx_ori,
                                                                                      self.idx_ori + self.ens_size)],
                                                                    dtype=np.int32)
                self.out_fields['Properties'].update({'Pert': np.array(ens_pert, dtype=np.float64),
                                                      'Mapper': pert_mapper(None, None, descr=True)})

            if self.wmast and self.has_obs:
                self.obs['Properties']['Members'] = np.array([s for s in range(self.idx_ori,
                                                                               self.idx_ori + self.ens_size)],
                                                             dtype=np.int32)
                self.obs['Properties'].update({'Pert': np.array(ens_pert, dtype=np.float64),
                                               'Mapper': pert_mapper(None, None, descr=True)})

        else:
            self.pert_mapper = None
            retcode = self.unperturbed_run(settings, self.obs)
            return retcode

        # SPLIT THE WORK IN BATCHES
        self.pcount = list(range(self.ens_size))
        self.pidxsp = [self.pcount[i * self.par_inst:(i + 1) * self.par_inst]
                       for i in range((self.ens_size + self.par_inst - 1) // self.par_inst)]
        self.psplit = [self.ens_pert[i * self.par_inst:(i + 1) * self.par_inst]
                       for i in range((self.ens_size + self.par_inst - 1) // self.par_inst)]
        if self.wmast and not self.sgl_run:
            self.logger.info(' Dealing with {} samples in {} batches'.format(self.ens_size,
                                                                             len(self.psplit)))

        # Creation of the result directory and storage of the results
        if self.wmast:
            if not os.path.exists(os.path.realpath(self.t2d_resd)):
                os.makedirs(os.path.realpath(self.t2d_resd))
        self.wcomm.Barrier()

        # Caller directory
        caller_cwd = os.getcwd()

        # RUN THE SAMPLE BY BATCHES
        for batch, pert in enumerate(self.psplit):
            self.t2d_activecomm = self.t2d_instcomm[len(pert)-1]
            self.first_batch = batch == 0
            if self.wmast:
                start_ti = time.time()
            if self.t2d_mast:
                self.obs_gath = {}
                self.fld_gath = {}
            if self.t2d_inst < len(pert):
                # Update communicator between active t2d masters
                self.t2d_activemcom = self.t2d_activecomm.Split(0 if self.t2d_mast else MPI.UNDEFINED,
                                                                key=self.wrank)

                # Creation of the result directory
                if not self.sgl_run:
                    self.pidx = self.pidxsp[batch]
                    resdir = str(self.pidx[self.t2d_inst] + self.idx_ori).zfill(5)
                    if self.t2d_resp is not None:
                        resdir = self.t2d_resp + '_' + resdir
                    self.t2d_ress = os.path.realpath(os.path.join(self.t2d_resd, resdir))
                else:
                    self.t2d_ress = os.path.realpath(self.t2d_resd)
                if self.t2d_mast and not os.path.exists(self.t2d_ress):
                    os.makedirs(self.t2d_ress)

                # All the processes in the communicator instance execute their own t2d
                self.t2d_comm.Barrier()
                self.run_t2d(pert[self.t2d_inst])
                self.t2d_comm.Barrier()

                # Order the fields in a dictionary for gathering
                if self.treat_fields and self.t2d_mast and not self.sgl_run:
                    self.fld_gath[self.pidx[self.t2d_inst]] = self.fld_inst

                # Order the observations in a dictionary for gathering
                if self.has_obs and self.t2d_mast and not self.sgl_run:
                    self.obs_gath[self.pidx[self.t2d_inst]] = self.Hx_inst

                # Storage of the results
                self.store_output()

            # Synchro the ressources upon termination of a batch
            self.wcomm.Barrier()
            # Collect and update the fields of interest on the overall master
            if self.treat_fields:
                self.gather_fld()
            # Collect and update the observed values on the overall master
            if self.has_obs:
                self.gather_obs()

            # End of batch iterate
            if self.wmast and not self.sgl_run:
                self.logger.info(' Completed batch {} up to sample {} in {:.3f} sec.'
                                 .format(batch, self.pidx[-1], time.time() - start_ti))

        # Complete the observation operator output with observation depending on the ensemble
        self.apply_final_H()

        # Write out the statistics Selafin file
        if self.has_fields:
            self.write_stat_file()

        # Reset default run mode is for ensembles
        self.sgl_run = False
        self.t2d_activecomm = self.wcomm

        # Upon termination go back to the caller directory
        os.chdir(caller_cwd)

    def single_run(self,
                   settings,
                   pert=None,
                   pert_mapper=None,
                   fields=None,
                   obs=None):
        """
        Perform a single run with application of an increment or pert
        @param settings    (dict) settings dictionary (cf. comments of ensemble_run)
        @param pert        (list) single perturbation. It is a list only first el. used
        @param pert_mapper (func) mapper for applying the perturbations
        @param fields      (dict) fields of interest at given times and settings for plots
        @param obs         (dict) location of the observations
        """
        if self.wmast:
            self.logger.info(' Single run')
            if pert is not None:
                if pert.ndim > 1:
                    pert = [pert[0]]
                else:
                    pert = [pert]
        self.sgl_run = True
        self.ensemble_run(settings, pert, pert_mapper, fields, obs)

    def unperturbed_run(self,
                        settings,
                        fields=None,
                        obs=None):
        """
        Perform a single run without perturbations
        @param settings (dict) settings dictionary (cf. comments of ensemble_run)
        @param fields   (dict) fields of interest at given times and settings for plots
        @param obs      (dict) location of the observations
        """
        if self.wmast:
            self.logger.info(' Single unperturbed run')
        # BROADCAST OF THE INPUT
        # Settings
        self.sgl_run = True
        self.t2d_resd = '.'
        self.t2d_inpd = None
        self.t2d_sglin = True
        # Reformat keys to lowercase single spacing
        settings = {' '.join(k.lower().split()): v for k, v in settings.items()}
        self.settings = self.wcomm.bcast(settings, root=0)
        if 'results dir' in self.settings:
            self.t2d_resd = self.settings['results dir']
        if 'restart dir' in self.settings:
            self.t2d_inpd = self.settings['restart dir']
        self.t2d_resd = os.path.realpath(self.t2d_resd)
        if self.t2d_inpd:
            self.t2d_inpd = os.path.realpath(self.t2d_inpd)
        self.ens_size = 1
        self.pert_mapper = None

        # Observations
        self.has_obs = False
        self.has_obs_fields = False
        if self.wmast:
            self.obs = EnsObs()
            self.has_obs = obs is not None and len(obs) > 0
            if self.has_obs:
                for v in EnsObs(obs).vars:
                    for t in obs[v]:
                        if 'val' in obs[v][t]:
                            if not isinstance(obs[v][t]['val'], np.ndarray):
                                obs[v][t]['val'] = np.array(obs[v][t]['val'], dtype=np.float64)
                        if 'tru' in obs[v][t]:
                            if not isinstance(obs[v][t]['tru'], np.ndarray):
                                obs[v][t]['tru'] = np.array(obs[v][t]['tru'], dtype=np.float64)
                        if 'std' in obs[v][t]:
                            if not isinstance(obs[v][t]['std'], np.ndarray):
                                obs[v][t]['std'] = np.array(obs[v][t]['std'], dtype=np.float64)
                        if 'instr' in obs[v][t]:
                            instrs = [' '.join(k.lower().split()) for k in obs[v][t]['instr']]
                            chv_id = [i for i in range(len(obs[v][t]['pos'])) if 'chan' in instrs[i]]  #TODO: ADAPT WITH self.obs['Properties']['Chan Vese']['type_cv'] == 'distance' or 'functional'
                            if len(chv_id) > 0:
                                if not self.has_obs_fields:
                                    obs_fields = EnsFields()
                                    if 'Properties' in self.obs:
                                        obs_fields['Properties'] = deepcopy(self.obs['Properties'])
                                    else:
                                        obs_fields['Properties'] = {'time origin': 'absolute'}
                                    self.has_obs_fields = True
                                if v.upper()[0] not in obs_fields:
                                    obs_fields[v.upper()[0]] = {'timelist':[]}
                                obs_fields[v.upper()[0]]['timelist'].append(t)

        self.has_obs = self.wcomm.bcast(self.has_obs, root=0)
        self.has_obs_fields = self.wcomm.bcast(self.has_obs_fields, root=0)
        if self.has_obs:
            self.obs_t_init = False
            if self.wmast:
                self.obs = EnsObs(obs)
                if 'Properties' in self.obs:
                    self.obs['Properties'].update({'Run': 'Unperturbed'})
                else:
                    self.obs['Properties'] = {'Run': 'Unperturbed'}

        # Fields of interest
        self.has_fields = False
        self.treat_fields = False
        if self.wmast:
            self.out_fields = EnsFields()
            self.has_fields = fields is not None and len(fields) > 0
            self.treat_fields = self.has_fields or self.has_obs_fields
        self.has_fields = self.wcomm.bcast(self.has_fields, root=0)
        self.treat_fields = self.wcomm.bcast(self.treat_fields, root=0)
        if self.treat_fields:
            self.fld_t_init = False
            self.in_fields = {}
            if self.wmast:
                if self.has_fields:
                    self.in_fields = EnsFields(fields)
                    if self.has_obs_fields:
                        self.in_fields = self.in_fields.join(obs_fields)
                else:
                    if self.has_obs_fields:
                        self.in_fields = obs_fields
            self.in_fields = self.wcomm.bcast(EnsFields(self.in_fields), root=0)
            if self.wmast:
                self.out_fields['Properties'] = {'Run': 'Unperturbed'}
                for v in self.in_fields.vars:
                    self.out_fields[v] = {}

        # Selafin output
        self.cust_slf = False
        self.slf_tlist = False
        self.slf_as_fld = False
        self.slf_end_only = False
        if 'slf freq' in self.settings:
            self.slf_freq = self.settings['slf freq']
            self.slf_end_only = self.slf_freq <= 0
            self.cust_slf = True
        if 'slf timelist' in self.settings:
            self.slf_tlist = True
            self.cust_slf = True
        if self.has_fields:
            if 'slf as fields' in self.settings:
                self.slf_as_fld = self.settings['slf as fields']
                self.cust_slf = self.cust_slf or self.slf_as_fld
                if self.slf_as_fld:
                    self.slf_freq = 1

        # Restart output
        self.cust_rst = False
        self.rst_tlist = False
        self.rst_end_only = False
        if 'rst freq' in self.settings:
            self.rst_freq = self.settings['rst freq']
            self.rst_end_only = self.rst_freq <= 0
            self.cust_rst = True
        if 'rst timelist' in self.settings:
            self.rst_tlist = True
            self.cust_rst = True

        # Creation of the result directory and storage of the results
        if self.wmast:
            if not os.path.exists(os.path.realpath(self.t2d_resd)):
                os.makedirs(os.path.realpath(self.t2d_resd))
        self.wcomm.Barrier()

        # Caller directory
        caller_cwd = os.getcwd()

        # Single instance for single run
        if self.t2d_inst == 0:
            self.t2d_activecomm = self.t2d_instcomm[0]
            # Creation of the result directory
            self.t2d_ress = os.path.realpath(self.t2d_resd)
            if self.t2d_mast and not os.path.exists(self.t2d_ress):
                os.makedirs(self.t2d_ress)

            # Execute telemac
            self.t2d_comm.Barrier()
            self.run_t2d(pert=None)
            self.t2d_comm.Barrier()

            # Storage of the results
            self.store_output()

        # Collect and update the fields of interest on the overall master
        if self.treat_fields:
            self.gather_fld()

        # Collect and update the observed values on the overall master
        if self.has_obs:
            self.gather_obs()

        # Complete the observation operator output with observation depending on fields
        self.apply_final_H()

        # Reset default run mode is for ensembles
        self.sgl_run = False
        self.t2d_activecomm = self.wcomm

        # Upon termination go back to the caller directory
        os.chdir(caller_cwd)

    @property
    def master(self):
        """
        Getter of the overall process switch from the caller
        """
        return self.wmast  # For access from the caller

    @property
    def fields(self):
        return self.get_fields()

    def get_fields(self):
        """
        Getter of the current fields of interest dictionary on overall master only
        """
        if self.wmast:
            return self.out_fields
        else:
            return None

    @property
    def Hx(self):
        return self.get_obs()

    def get_obs(self):
        """
        Getter of the current obs dictionary on overall master only
        """
        if self.wmast:
            return self.obs
        else:
            return None

    def run_t2d(self, pert):
        """
        Driver of single telemac2d parallel applications
        @param pert (array) current perturbation
        """

        # TELEMAC SET UP
        os.chdir(self.t2d_wksp)
        # Restart management
        if self.t2d_inpd:
            if self.t2d_sglin:
                self.t2d_inps = os.path.realpath(self.t2d_inpd)
            else:
                inpdir = str(self.pidx[self.t2d_inst] + self.idx_ori).zfill(5)
                if self.t2d_resp is not None:
                    inpdir = self.t2d_resp + '_' + inpdir
                self.t2d_inps = os.path.realpath(os.path.join(self.t2d_inpd, inpdir))
            if self.t2d_rstf is None:
                inpfile = os.path.join(self.t2d_inps,self.t2d_resf)
            else:
                inpfile = os.path.join(self.t2d_inps,self.t2d_rstf)
            if self.t2d_mast:
                if os.path.exists('T2DPRE'):
                    if os.path.islink('T2DPRE'):
                        os.unlink('T2DPRE')
                    else:
                        os.remove('T2DPRE')
                os.symlink(inpfile, 'T2DPRE')
            self.t2d_comm.Barrier()

        recompile = None
        if self.wmast:
            recompile = False
            if self.t2d_user is not None:
                recompile = not os.path.isfile(self.t2d_libu) \
                            or os.path.getmtime(self.t2d_user) > os.path.getmtime(self.t2d_libu)
                if recompile:
                    libdir = os.path.dirname(self.t2d_libu)
                    if os.path.isfile(self.t2d_libu):
                        os.remove(self.t2d_libu)
                    if not os.path.exists(libdir):
                        os.makedirs(libdir)
                    self.logger.info(' Recompiling user lib from user file {}'.format(os.path.basename(self.t2d_user)))
                else:
                    self.logger.info(' Reusing provided user lib {}'.format(os.path.basename(self.t2d_libu)))
                    shutil.copy2(self.t2d_libu, 'libuser_fortran.so')
        dorecompile = self.t2d_activecomm.bcast(recompile, root=0)
        self.t2d = Telemac2d('T2DCAS', user_fortran=self.t2d_user, comm=self.t2d_comm,
                             recompile=dorecompile, log_lvl=self.log_lvl, stdout=0)
        if dorecompile:
            self.wcomm.Barrier()
            if self.wmast:
                newlib = sorted(glob.glob('libuser_fortran.*'),
                                key=os.path.getmtime)[-1]
                shutil.copy2(newlib, self.t2d_libu)

        self.t2d.set_case()
        if 'restart time' in self.settings:
            if self.settings['restart time'] is not None and self.settings['restart time'] >= 0:
                starttime = self.settings['restart time']
                rstfile = TelemacFile('T2DPRE', log_lvl=self.log_lvl)
                rsttimes = rstfile.times.tolist()
                if starttime in rsttimes:
                    self.t2d.set('MODEL.START_RECORD',rsttimes.index(starttime))
                else:
                    raise Exception("\nRESTART TIME {} NOT IN RESTART FILE\n".format(starttime))
                rstfile.close()
                del rstfile
        if 'reset initial time' in self.settings:
            self.t2d.set('MODEL.RAZTIM',self.settings['reset initial time'])
        self.t2d.init_state_default()
        mardat = [self.t2d.get('MODEL.MARDAT',i) for i in range(3)]
        martim = [self.t2d.get('MODEL.MARTIM',i) for i in range(3)]
        self.ori_date = datetime.datetime(*mardat,*martim)
        self.dt = self.t2d.get('MODEL.DT')
        self.at0 = self.t2d.get('MODEL.AT')
        if self.t2d_tune is not None and self.log_lvl.upper() == 'DEBUG' and self.wmast:
            print('DEBUG:Telemac2DStudy: User defined telemac procedure\n   {}'
                  .format(self.t2d_tune(None, descr=True)))

        # Preload the mesh triangulation and the bottom elevation on master only
        if self.t2d_mtri is None:
            self.t2d._set_parallel_array()
            _, _, _ = self.t2d.get_mesh()
            if self.t2d_size > 1:
                v_l2g = np.vectorize(lambda i: self.t2d._knolg[i])
                tri_list = self.t2d_comm.gather(v_l2g(self.t2d.tri), root=0)
                if self.t2d_mast:
                    self.mesh_tri = np.concatenate([ik for ik in tri_list], axis=0)
            else:
                self.mesh_tri = self.t2d.tri
            self.mesh_x = self.t2d.mpi_get_array('MODEL.X',root=0)
            self.mesh_y = self.t2d.mpi_get_array('MODEL.Y',root=0)
            if self.t2d_mast:
                self.t2d_mtri = mtri.Triangulation(self.mesh_x, self.mesh_y, self.mesh_tri)
            else:
                self.mesh_tri = None
                self.t2d_mtri = -1
            self.t2d_zref = self.t2d.mpi_get_array('MODEL.BOTTOMELEVATION', root=0)

        # Selafin output settings
        self.slf_times=[]
        self.slf_fld_freq = []
        self.slf_fld_tlist = []
        if self.cust_slf:
            if self.slf_as_fld or self.slf_tlist:
                self.t2d.set('MODEL.GRAPH_PERIOD', 1)
            else:
                if self.slf_freq > 0:
                    self.t2d.set('MODEL.GRAPH_PERIOD', int(float(self.slf_freq) / self.dt))
            if self.slf_tlist and not (self.has_fields and self.slf_as_fld):
                if 'slf freq' in self.settings:
                    if self.slf_freq > 0:
                        self.slf_fld_freq.append(self.slf_freq)
                self.slf_tori = self.at0
                if 'slf origin' in self.settings:
                    self.slf_tori = self.settings['slf origin']
                    if self.slf_tori is None:
                        self.slf_tori = self.at0
                    elif isinstance(self.slf_tori, str):
                        try:
                            refdate = datetime.datetime.fromisoformat(self.slf_tori)
                            self.slf_tori = (refdate - self.ori_date).total_seconds()
                        except ValueError:
                            if self.slf_tori.lower() == 'absolute' or \
                               self.slf_tori.lower() == 'event':
                                self.slf_tori = 0
                            else:
                                self.slf_tori = self.at0
                for t in self.settings['slf timelist']:
                    if isinstance(t, str):
                        try:
                            tdate = datetime.datetime.fromisoformat(t)
                            t = (tdate - self.ori_date).total_seconds() - self.slf_tori
                        except ValueError:
                            t = float(t)
                    self.slf_fld_tlist.append(t + self.slf_tori)

        # Restart output settings
        self.rst_times=[]
        self.rst_fld_freq = []
        self.rst_fld_tlist = []
        if self.cust_rst:
            if self.rst_tlist:
                self.t2d.set('MODEL.RESTART_PERIOD', 1)
            else:
                if self.rst_freq > 0:
                    self.t2d.set('MODEL.RESTART_PERIOD', int(float(self.rst_freq) / self.dt))
            if self.rst_tlist:
                if 'rst freq' in self.settings:
                    if self.rst_freq > 0:
                        self.rst_fld_freq.append(self.rst_freq)
                self.rst_tori = self.at0
                if 'rst origin' in self.settings:
                    self.rst_tori = self.settings['rst origin']
                    if self.rst_tori is None:
                        self.rst_tori = self.at0
                    elif isinstance(self.rst_tori, str):
                        try:
                            refdate = datetime.datetime.fromisoformat(self.rst_tori)
                            self.rst_tori = (refdate - self.ori_date).total_seconds()
                        except ValueError:
                            if self.rst_tori.lower() == 'absolute' or \
                               self.rst_tori.lower() == 'event':
                                self.rst_tori = 0
                            else:
                                self.rst_tori = self.at0
                for t in self.settings['rst timelist']:
                    if isinstance(t, str):
                        try:
                            tdate = datetime.datetime.fromisoformat(t)
                            t = (tdate - self.ori_date).total_seconds() - self.rst_tori
                        except ValueError:
                            t = float(t)
                    self.rst_fld_tlist.append(t + self.rst_tori)

            # Merge restart and output if exact restart mode is not active
            if self.t2d_rstf is None:
                if self.cust_slf:
                    if self.rst_tlist:
                        self.slf_tlist = self.slf_tlist or self.rst_tlist
                        for t in self.rst_fld_freq:
                            if t not in self.slf_fld_freq:
                                self.slf_fld_freq.append(t)
                        for t in self.rst_fld_tlist:
                            if t not in self.slf_fld_tlist:
                                self.slf_fld_tlist.append(t)
                        if not self.slf_tlist:
                            self.t2d.set('MODEL.GRAPH_PERIOD', 1)
                    else:
                        if self.rst_freq > 0:
                            if self.slf_freq >0:
                                self.slf_freq = gcd(self.rst_freq, self.slf_freq)
                                self.t2d.set('MODEL.GRAPH_PERIOD',
                                             int(float(self.slf_freq) / self.dt))
                else:
                    self.cust_slf = True
                    if self.rst_tlist:
                        self.slf_tlist = self.rst_tlist
                        self.slf_fld_freq = self.rst_fld_freq
                        self.slf_fld_tlist = self.rst_fld_tlist
                        if self.slf_tlist:
                            self.t2d.set('MODEL.GRAPH_PERIOD', 1)
                    else:
                        self.slf_freq = self.rst_freq
                        self.t2d.set('MODEL.GRAPH_PERIOD',
                                     int(float(self.slf_freq) / self.dt))

        # Pretreat the fields of interest if needed
        if self.treat_fields:
            if self.t2d_size > 1:
                self.npoin = self.t2d.mpi_get_npoin()
            else:
                self.npoin = self.t2d.get('MODEL.NPOIN')
            self.pretreat_fields()

        # Pretreat the observations if needed
        if self.has_obs:
            self.pretreat_obs()

        # Initial field treatment
        if self.treat_fields:
            self.store_field(self.at0, initial=True)
        if self.has_obs and self.at0 in self.obs_tv:
            self.apply_H(self.at0)

        # Main integration loop
        ntstp = self.t2d.get('MODEL.NTIMESTEPS')
        if 'run length' in self.settings:
            valid_duration = False
            run_length = self.settings['run length']
            if isinstance(run_length, int) or isinstance(run_length, float):
                run_length = float(run_length)
                valid_duration = True
            if isinstance(run_length, str):
                try:
                    run_length = isodate.parse_duration(run_length).total_seconds()
                    valid_duration = True
                except (isodate.isoerror.ISO8601Error, ValueError):
                    valid_duration = False
            if valid_duration:
                if run_length % self.dt == 0:
                    ntstp = int(run_length/self.dt)
                else:
                    raise Exception("\nRUN LENGTH {} IS NOT A MULTIPLE OF THE TIME STEP {}\n".format(self.settings['run length'],self.dt))
            else:
                raise Exception("\nRUN LENGTH {} IS NOT A VALID DURATION FORMAT\n".format(self.settings['run length']))
        # Select the output strategy
        std_out_slf = not (self.slf_as_fld or self.slf_tlist or self.slf_end_only)
        if self.t2d_rstf is None:
            std_out_rst = True
        else:
            std_out_rst = not (self.rst_tlist or self.rst_end_only)
            if std_out_rst and not std_out_slf:
                f = self.t2d.get('MODEL.RESTART_PERIOD')
                if f > 0 and f not in self.rst_fld_freq:
                    self.rst_fld_freq.append(f)
        if std_out_slf and not std_out_rst:
            f = self.t2d.get('MODEL.GRAPH_PERIOD')
            if f > 0 and f not in self.slf_fld_freq:
                self.slf_fld_freq.append(f)
        std_out = std_out_slf and std_out_rst # In such a case use the full compute step

        for tstp in range(ntstp):
            # Apply the testcase perturbations
            if self.pert_mapper is not None and pert is not None:
                self.pert_mapper(self.t2d, pert)
            # Apply the user defined model tunings
            if self.t2d_tune is not None:
                self.t2d_tune(self.t2d)
            # Compute one time step
            self.t2d_comm.Barrier()
            if std_out:
                self.t2d.run_one_time_step()
                curr_time = self.t2d.get('MODEL.AT')
            else:
                self.t2d.run_one_time_step_compute()
                curr_time = self.t2d.get('MODEL.AT')
                if self.slf_as_fld or self.slf_tlist or len(self.slf_fld_freq) > 0:
                    # Write slf record
                    store = curr_time in self.slf_fld_tlist
                    for f in self.slf_fld_freq:
                        store = store or (curr_time - self.at0) % f == 0
                    if 'slf initial' in self.settings and curr_time == self.at0:
                        if curr_time not in self.slf_times:
                            store = store and self.settings['slf initial']
                    if store:
                        self.slf_times.append(curr_time)
                        self.t2d.run_one_time_step_res()
                if self.t2d_rstf is not None:
                    if self.rst_tlist or len(self.rst_fld_freq) > 0:
                        # Write slf record
                        store = curr_time in self.rst_fld_tlist
                        for f in self.rst_fld_freq:
                            store = store or (curr_time - self.at0) % f == 0
                        if store:
                            self.rst_times.append(curr_time)
                            self.t2d.run_one_time_step_rst()

            # Collect and plot fields:
            if self.treat_fields:
                self.store_field(curr_time)
            # Collect observations                    
            if self.has_obs and curr_time in self.obs_tv:
                self.apply_H(curr_time)

        # Final field treatment
        self.atf = curr_time
        if self.treat_fields:
            self.store_field(curr_time, final=True)
        if not std_out_slf:
            if curr_time not in self.slf_times:
                store = True
                if 'slf final' in self.settings:
                    store = self.settings['slf final']
                if store:
                    self.t2d.run_one_time_step_res()
        if not std_out_rst:
            if curr_time not in self.rst_times:
                store = True
                if 'rst final' in self.settings:
                    store = self.settings['rst final']
                if store:
                    self.t2d.run_one_time_step_rst()

        # End of the execution
        self.t2d.finalize()
        # Wait for all the processes of the instance
        self.t2d_comm.Barrier()
        # Cleaning
        del self.t2d

    def pretreat_fields(self):
        """
        Prepare the field dictionary to make it compliant with timestepping
        """
        # Prepare the time fields only once
        if not self.fld_t_init:
            self.fld_t_init = True
            self.fld_tori = self.at0
            if 'Properties' in self.in_fields:
                if 'time origin' in self.in_fields['Properties']:
                    self.fld_tori = self.in_fields['Properties']['time origin']
                    if self.fld_tori is None:
                        self.fld_tori = self.at0
                    elif isinstance(self.fld_tori, str):
                        try:
                            refdate = datetime.datetime.fromisoformat(self.fld_tori)
                            self.fld_tori = (refdate - self.ori_date).total_seconds()
                        except ValueError:
                            if self.fld_tori.lower() == 'absolute' or \
                               self.fld_tori.lower() == 'event':
                                self.fld_tori = 0
                            else:
                                self.fld_tori = self.at0
                del self.in_fields['Properties']
            for v in self.in_fields:
                if 'timelist' in self.in_fields[v]:
                    self.in_fields[v]['timelist'] = [t + self.fld_tori
                                                     for t in self.in_fields[v]['timelist']]
            for v in self.in_fields:
                if 'timelist' in self.in_fields[v]:
                    if 'timefreq' in self.in_fields[v]:
                        for t in self.in_fields[v]['timelist']:
                            if (t - self.at0) % self.in_fields[v]['timefreq'] == 0:
                                self.in_fields[v]['timelist'].remove(t)
                    self.in_fields[v]['tlistmod'] = [self.dt * round(t / self.dt)
                                                     for t in self.in_fields[v]['timelist']]
                else:
                    self.in_fields[v]['tlistmod'] = []
                if 'initial' not in self.in_fields[v]:
                    self.in_fields[v]['initial'] = False
                if 'final' not in self.in_fields[v]:
                    self.in_fields[v]['final'] = False

            # Prepare decision times for selafin output
            self.slf_times = []
            if self.slf_as_fld:
                self.slf_fld_freq = []
                self.slf_fld_tlist = []
                for v in self.in_fields:
                    if 'timefreq' in self.in_fields[v]:
                        if self.in_fields[v]['timefreq'] not in self.slf_fld_freq:
                            self.slf_fld_freq.append(self.in_fields[v]['timefreq'])
                    for t in self.in_fields[v]['tlistmod']:
                        if t not in self.slf_fld_tlist:
                            self.slf_fld_tlist.append(t)

        # Prepare dictionary for results storage
        if self.t2d_mast:
            self.fld_inst = {}

    def store_field(self, curr_time, initial=False, final=False):
        """
        Store a field of interest at given times
        @param curr_time (float) current simulation time
        @param initial   (bool)  extra call for initial state
        @param final     (bool)  extra call for final state
        """
        store = False
        store_v = {}
        # Scan the variables
        for v in self.in_fields:
            fld = self.in_fields[v]
            # Detect storage
            if 'timefreq' in fld:
                curr_freq = curr_time > self.at0 and \
                            (curr_time - self.at0) % fld['timefreq'] == 0
            else:
                curr_freq = False
            store_v[v] = curr_time in fld['tlistmod'] or curr_freq \
                         or (final and fld['final'] and curr_time not in fld['tlistmod']
                             and not curr_freq) \
                         or (initial and curr_time == self.at0 and fld['initial'])
            store = store or store_v[v]

        if not store:
            return

        if self.t2d_mast:
            self.fld_inst[curr_time] = {}
        # Scan the variables
        for v in self.in_fields:
            if store_v[v]:
                if v.upper() == 'H':
                    field = self.t2d.mpi_get_array('MODEL.WATERDEPTH', root=0)
                if v.upper() == 'Z':
                    fieldh = self.t2d.mpi_get_array('MODEL.WATERDEPTH', root=0)
                    field = self.t2d.mpi_get_array('MODEL.BOTTOMELEVATION', root=0)
                    if self.t2d_mast:
                        field = field + fieldh
                if self.t2d_mast:
                    self.fld_inst[curr_time][v] = field
                    # Plot results
                    self.plot_field(v, field, curr_time)

    def gather_fld(self):
        """
        Collect all the extracted fields on the overall master
        and perfom some statistics
        """
        if self.wmast and 'Mesh x' not in self.out_fields['Properties']:
            self.out_fields['Properties']['Mesh x'] = self.mesh_x
            self.out_fields['Properties']['Mesh y'] = self.mesh_y
            self.out_fields['Properties']['Mesh tri'] = self.mesh_tri

        if not self.sgl_run:
            if self.t2d_mast and not self.wmast:
                ldict = len(self.fld_gath)
                self.t2d_mcom.send(ldict, dest=0, tag=140871)
                if ldict > 0:
                    for tag, s in enumerate(self.fld_gath.keys()):
                        buff = {s: self.fld_gath[s]}
                        self.t2d_mcom.send(buff, dest=0, tag=tag)
            if self.wmast:
                fld_samples = deepcopy(self.fld_gath)
                for src in range(1, self.par_inst):
                    ldict = self.t2d_mcom.recv(source=src, tag=140871)
                    for tag in range(ldict):
                        buff = self.t2d_mcom.recv(source=src, tag=tag)
                        fld_samples.update(buff)
                for s in fld_samples:
                    for t in fld_samples[s]:
                        for v in fld_samples[s][t]:
                            if t not in self.out_fields[v]:
                                self.out_fields[v][t] = {}
                            if 'Ensemble' not in self.out_fields[v][t]:
                                shape = [self.ens_size, self.npoin]
                                self.out_fields[v][t]['Ensemble'] = np.zeros(shape,
                                                                             dtype=np.float64)
                            self.out_fields[v][t]['Ensemble'][s, :] = deepcopy(fld_samples[s][t][v])

                for v in self.out_fields.var_list():
                    for t in self.out_fields[v]:
                        self.out_fields[v][t]['Ens mean'] = self.out_fields[v][t]['Ensemble'].mean(0)
                        self.out_fields[v][t]['Ens std'] = self.out_fields[v][t]['Ensemble'].std(0,ddof=1)
                        self.plot_field(v, self.out_fields[v][t]['Ens mean'], t, mean_plot=True)
                        self.plot_field(v, self.out_fields[v][t]['Ens std'], t, std_plot=True)

        else:
            if self.wmast:
                for t in self.fld_inst:
                    for v in self.fld_inst[t]:
                        if t not in self.out_fields[v]:
                            self.out_fields[v][t] = {}
                            self.out_fields[v][t]['Values'] = deepcopy(self.fld_inst[t][v])

    def write_stat_file(self):
        """
        Write the statistics of the ensemble in a selafin file.
        Recover the selafin definitions from the geometry file.
        """
        if self.sgl_run:
            self.logger.debug('Skipping statistics file writing for single runs')
            return

        if self.wmast:
            geo_file = TelemacFile('T2DGEO', log_lvl=self.log_lvl)
            self.stat_file = {}
            for v in self.out_fields.var_list():
                filename = os.path.join(self.t2d_resd,
                                        v + '_ens_stats_{:05d}_{:05d}.slf'.format(self.idx_ori,
                                                                                  self.idx_ori + self.ens_size - 1))
                if os.path.isfile(filename):
                    os.remove(filename)
                self.stat_file[v] = TelemacFile(filename, access='w', log_lvl=self.log_lvl)
                # Import file structure
                self.stat_file[v].read(geo_file)
                # New settings
                self.stat_file[v].title = 'Statistics for {} on {} members'.format(v, self.ens_size)

                self.stat_file[v].nvar = 2
                self.stat_file[v].varnames = [v + '_MEAN', v + '_STD']
                self.stat_file[v].varunits = ['M', 'M']
                timelist = sorted(self.out_fields[v].keys())
                self.stat_file[v]._ntimestep = len(timelist)
                self.stat_file[v]._times = np.array(timelist)
                self.stat_file[v]._values = np.zeros((self.stat_file[v]._ntimestep, self.stat_file[v]._nvar,
                                                      self.stat_file[v].npoin2),
                                                     dtype=np.float64)
                for rec, t in enumerate(timelist):
                    self.stat_file[v]._values[rec, 0, :] = \
                        deepcopy(self.out_fields[v][t]['Ens mean'])
                    self.stat_file[v]._values[rec, 1, :] = \
                        deepcopy(self.out_fields[v][t]['Ens std'])
                # Write and close the files
                self.stat_file[v].write()
                self.stat_file[v].close()
            # Close and clean the template file
            geo_file.close()
            del geo_file

    def pretreat_obs(self):
        """
        Reorder the observation dictionary to bring time at topmost level
        """

        # Prepare the time fields only once
        if not self.obs_t_init:
            if self.wmast:
                if self.wmast and self.log_lvl == 'DEBUG':
                    print('DEBUG:Telemac2DStudy: Input observation locations')
                    for v in self.obs.var_list():
                        print("'{}':".format(v))
                        for t in sorted(self.obs[v].keys()):
                            print("   {:4.0f}:".format(t))
                            for f in self.obs[v][t]:
                                print("          {}:".format(f), self.obs[v][t][f])

                # Clean the output structure from previous results
                if self.first_batch:
                    for v in self.obs.var_list():
                        for t in self.obs.times_list(v):
                            slot = self.obs[v][t]
                            if 'Hx' in slot:
                                del slot['Hx']
                            if 'Hx mean' in slot:
                                del slot['Hx mean']
                            if 'Hx anom' in slot:
                                del slot['Hx anom']
                            if 'Hx std' in slot:
                                del slot['Hx std']
                            if 'Misfit' in slot:
                                del slot['Misfit']
                            if 'Misfit mean' in slot:
                                del slot['Misfit mean']
                            if 'Misfit std' in slot:
                                del slot['Misfit std']
                            if 'Nature misfit' in slot:
                                del slot['Nature misfit']
                            if 'Nature misfit mean' in slot:
                                del slot['Nature misfit mean']
                            if 'Nature misfit std' in slot:
                                del slot['Nature misfit std']
                            if 'C0' in slot:
                                del slot['C0']
                            if 'C1' in slot:
                                del slot['C1']
                            if 'dn' in slot:
                                del slot['dn']
                            if 'dp' in slot:
                                del slot['dp']

                # Next neighbour time interpolation : cluster the observations to the
                # closest model timestep and keep track of the original time
                self.obs_tori = self.at0
                if 'Properties' in self.obs:
                    if 'time origin' in self.obs['Properties']:
                        self.obs_tori = deepcopy(self.obs['Properties']['time origin'])
                        if self.obs_tori is None:
                            self.obs_tori = self.at0
                        elif isinstance(self.obs_tori, str):
                            try:
                                refdate = datetime.datetime.fromisoformat(self.obs_tori)
                                self.obs_tori = (refdate - self.ori_date).total_seconds()
                            except ValueError:
                                if self.obs_tori.lower() == 'absolute' or \
                                   self.obs_tori.lower() == 'event':
                                    self.obs_tori = 0
                                    self.obs['Properties']['time origin'] = self.ori_date.isoformat()
                                else:
                                    self.obs_tori = self.at0
                                    self.obs['Properties']['time origin'] = \
                                        (self.ori_date+datetime.timedelta(seconds=self.at0)).isoformat()
                
                self.tobs = {}
                for v in self.obs.var_list():
                    self.tobs[v] = {}
                    for t_in in sorted(self.obs[v]):
                        t = t_in + self.obs_tori
                        nobs = self.obs[v][t_in]['pos']
                        trnd = self.dt * round(t / self.dt)
                        if trnd not in self.tobs[v]:
                            self.tobs[v][trnd] = {'pos': [], 'loc': [], 'instr': [], 'val': [], 'std': [], 'mod bias': [], 'time': []}
                        self.tobs[v][trnd]['pos'].extend(self.obs[v][t_in]['pos'])
                        if 'loc' in self.obs[v][t_in]:
                            self.tobs[v][trnd]['loc'].extend(self.obs[v][t_in]['loc'])
                        else:
                            self.tobs[v][trnd]['loc'].extend([None for p in self.obs[v][t_in]['pos']])
                        if 'instr' in self.obs[v][t_in]:
                            self.tobs[v][trnd]['instr'].extend(self.obs[v][t_in]['instr'])
                        else:
                            self.tobs[v][trnd]['instr'].extend(['in situ' for p in self.obs[v][t_in]['pos']])
                        if 'val' in self.obs[v][t_in]:
                            self.tobs[v][trnd]['val'].extend(self.obs[v][t_in]['val'])
                        if 'tru' in self.obs[v][t_in]:
                            if 'tru' not in self.tobs[v][trnd]:
                                self.tobs[v][trnd]['tru'] = []
                            self.tobs[v][trnd]['tru'].extend(self.obs[v][t_in]['tru'])
                        if 'std' in self.obs[v][t_in]:
                            self.tobs[v][trnd]['std'].extend(self.obs[v][t_in]['std'])
                        if 'mod bias' in self.obs[v][t_in]:
                            self.tobs[v][trnd]['mod bias'].extend(self.obs[v][t_in]['mod bias'])
                        else:
                            self.tobs[v][trnd]['mod bias'].extend([0.0 for p in self.obs[v][t_in]['pos']])
                        self.tobs[v][trnd]['time'].extend([t_in for p in nobs])
                        if 'Hx' not in self.obs[v][t_in]:
                            shape = [self.ens_size, len(nobs)] if not self.sgl_run else [len(nobs)]
                            self.obs[v][t_in]['Hx'] = np.zeros(shape, dtype=np.float64)
                        
                        instrs = [' '.join(k.lower().split()) for k in self.tobs[v][trnd]['instr']]
                        points = self.tobs[v][trnd]['pos']
                        chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                        if len(chv_id) > 0:
                            if 'C0' not in self.obs[v][t_in]:
                                shape = [self.ens_size, len(nobs)] if not self.sgl_run else [len(nobs)]
                                self.obs[v][t_in]['C0'] = np.zeros(shape, dtype=np.float64)
                            if 'C1' not in self.obs[v][t_in]:
                                shape = [self.ens_size, len(nobs)] if not self.sgl_run else [len(nobs)]
                                self.obs[v][t_in]['C1'] = np.zeros(shape, dtype=np.float64)
                            if 'dn' not in self.obs[v][t_in]:
                                shape = [self.ens_size, len(nobs)] if not self.sgl_run else [len(nobs)]
                                self.obs[v][t_in]['dn'] = np.zeros(shape, dtype=np.float64)
                            if 'dp' not in self.obs[v][t_in]:
                                shape = [self.ens_size, len(nobs)] if not self.sgl_run else [len(nobs)]
                                self.obs[v][t_in]['dp'] = np.zeros(shape, dtype=np.float64)

                # Store the observations in a time based dictionary
                tset = []
                for v in self.tobs:
                    for t in self.tobs[v]:
                        if t not in tset:
                            tset.append(t)
                tset = sorted(tset)

                self.obs_tv = {t: {} for t in tset}
                self.obs_srt = {t: {} for t in tset}
                for t in tset:
                    for v in self.tobs:
                        if t in self.tobs[v]:
                            self.obs_tv[t][v] = True
                            self.obs_srt[t][v] = deepcopy(self.tobs[v][t])
                            if not self.obs_srt[t][v]['val']:
                                del self.obs_srt[t][v]['val']
                            if 'tru' in self.obs_srt[t][v]:
                                if not self.obs_srt[t][v]['tru']:
                                    del self.obs_srt[t][v]['tru']
                            if not self.obs_srt[t][v]['std']:
                                del self.obs_srt[t][v]['std']
                if self.wmast and self.log_lvl == 'DEBUG':
                    print('DEBUG:Telemac2DStudy: Sorted observations locations')
                    for t in sorted(self.obs_srt.keys()):
                        print("{:4.0f}:".format(t))
                        for v in sorted(self.obs_srt[t].keys()):
                            print("    '{}':".format(v), self.obs_srt[t][v])

            else:
                if self.t2d_mast:
                    self.obs_srt = {}
                self.obs_tv = {}
            # Broadcast the useful structures to other processes
            if self.t2d_mast and not self.sgl_run:
                self.obs_srt = self.t2d_activemcom.bcast(self.obs_srt,root=0)
            self.obs_tv = self.t2d_activecomm.bcast(self.obs_tv,root=0)

        # Prepare dictionary for results storage
        if self.t2d_mast:
            self.Hx_inst = {}

    def apply_H(self, curr_time):
        """
        Extract the observed fields value interpolated at the obs locations
        at a given time
        @param curr_time (float) current simulation time
        """
        if curr_time in self.obs_tv:
            if self.t2d_mast:
                slot = self.obs_srt[curr_time]
                self.Hx_inst[curr_time] = {}
            else:
                slot = self.obs_tv[curr_time]
            for var in slot:
                if var.upper() == 'U':
                    field = self.t2d.mpi_get_array('MODEL.VELOCITYU', root=0)
                if var.upper() == 'V':
                    field = self.t2d.mpi_get_array('MODEL.VELOCITYV', root=0)
                if var.upper() == 'SPEED':
                    field = self.t2d.mpi_get_array('MODEL.VELOCITYU', root=0)
                    fieldv = self.t2d.mpi_get_array('MODEL.VELOCITYV', root=0)
                    if self.t2d_mast:
                        field = np.sqrt(field**2.+fieldv**2.)
                if var.upper()[0] == 'H':
                    field = self.t2d.mpi_get_array('MODEL.WATERDEPTH', root=0)
                if var.upper()[0] == 'Z':
                    fieldh = self.t2d.mpi_get_array('MODEL.WATERDEPTH', root=0)
                    if self.t2d_mast:
                        field = fieldh + self.t2d_zref
                if self.t2d_mast:
                    fld_interp = mtri.LinearTriInterpolator(self.t2d_mtri, field)
                    if var.upper()[0] == 'Z':
                        has_threshold, _, _ = detect_threshold(var[1:])
                        if has_threshold:
                            fieldh = np.where(fieldh > 1.e-3, fieldh, np.nan)
                        fldh_interp = mtri.LinearTriInterpolator(self.t2d_mtri, fieldh)
                    instrs = [' '.join(k.lower().split()) for k in slot[var]['instr']]
                    points = slot[var]['pos']
                    if 'loc' in slot[var]:
                        locs   = slot[var]['loc']
                    if 'noise' in slot[var]:
                        noise = slot[var]['noise']
                    self.Hx_inst[curr_time][var] = np.zeros(len(points),dtype=np.float64)
                    # Distinguish in situ observations from averaged observations
                    ins_id = [i for i in range(len(points)) if 'in situ' in instrs[i]]
                    ave_id = [i for i in range(len(points)) if 'avg' in instrs[i]]
                    swo_id = [i for i in range(len(points)) if 'swot' in instrs[i]]
                    med_id = [i for i in range(len(points)) if 's6' in instrs[i] or 'median' in instrs[i]]
                    flo_id = [i for i in range(len(points)) if 'flood' in instrs[i]]
                    chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                    if len(ins_id) + len(ave_id) + len(swo_id) + len(med_id) + len(flo_id) + len(chv_id) != len(points):
                        raise ValueError("Detected non valid instrument type at time "+str(curr_time))
                    # Interpolate in situ observations
                    if ins_id:
                        ins_pos = [points[i] for i in ins_id]
                        ins_bias = np.array([slot[var]['mod bias'][i]
                                             if ('mod bias' in slot[var] and
                                                 slot[var]['mod bias'][i] is not None and
                                                 not np.isnan(slot[var]['mod bias'][i]))
                                             else 0.0 for i in ins_id],
                                            dtype=np.float64)
                        self.Hx_inst[curr_time][var][ins_id] = \
                             np.array(fld_interp([pt[0] for pt in ins_pos],
                                                 [pt[1] for pt in ins_pos]).tolist(),
                                      dtype=np.float64) + ins_bias
                    # Interpolate averaged observations
                    for i in ave_id:
                        if var.upper()[0] == 'Z':
                            has_threshold, _, _ = detect_threshold(var[1:])
                            if has_threshold:
                                wet_threshold = parse_threshold(var[1:])
                            else:
                                wet_threshold = self.t2d_wetthr
                            mask_h = np.array(fldh_interp([pt[0] for pt in locs[i]],
                                                          [pt[1] for pt in locs[i]]).tolist(),
                                              dtype=np.float64)
                            if np.logical_and(~np.isnan(mask_h),mask_h > wet_threshold).sum() == 0:
                                self.Hx_inst[curr_time][var][i] = np.nan
                            else:
                                self.Hx_inst[curr_time][var][i] = \
                                    np.ma.array(fld_interp([pt[0] for pt in locs[i]],
                                                           [pt[1] for pt in locs[i]]).tolist(),
                                                mask=np.logical_or(np.isnan(mask_h), mask_h <= wet_threshold),
                                                dtype=np.float64).mean()
                            del mask_h
                        else:
                            self.Hx_inst[curr_time][var][i] = \
                                    np.nanmean(np.array(fld_interp([pt[0] for pt in locs[i]],
                                                                   [pt[1] for pt in locs[i]]).tolist(),
                                                        dtype=np.float64))
                    # Interpolate SWOT observations averaged by noise fraction
                    for i in swo_id:
                        if var.upper()[0] == 'Z':
                            has_threshold, _, _ = detect_threshold(var[1:])
                            if has_threshold:
                                wet_threshold = parse_threshold(var[1:])
                            else:
                                wet_threshold = wetthr
                            mask_h = np.array(fldh_interp([pt[0] for pt in locs[i]],
                                                          [pt[1] for pt in locs[i]]).tolist(),
                                              dtype=np.float64)
                            if np.logical_and(~np.isnan(mask_h),np.greater(mask_h, wet_threshold, where=np.isnan(mask_h)==False)).sum() == 0:
                                self.Hx_inst[curr_time][var][i] = np.nan
                            else:
                                z_interp = np.ma.array(fld_interp([pt[0] for pt in locs[i]],
                                                                  [pt[1] for pt in locs[i]]).tolist(),
                                                       mask=np.logical_or(np.isnan(mask_h), np.less_equal(mask_h, wet_threshold, where=np.isnan(mask_h)==False)),
                                                       dtype=np.float64)
                                if 'noise' in slot[var]:
                                    z_weight = np.ma.array(noise[i],mask=np.logical_or(np.isnan(mask_h), np.less_equal(mask_h, wet_threshold, where=np.isnan(mask_h)==False)),
                                                           dtype=np.float64) ** (-2.0)
                                    z_den = np.nansum(z_weight)
                                    z_partsum = z_interp * z_weight / z_den
                                    self.Hx_inst[curr_time][var][i] = np.nansum(z_partsum)
                                else:
                                    self.Hx_inst[curr_time][var][i] = z_interp.mean()
                            del mask_h
                        else:
                            self.Hx_inst[curr_time][var][i] = \
                               np.nanmean(np.array(fld_interp([pt[0] for pt in locs[i]],
                                                              [pt[1] for pt in locs[i]]).tolist(),
                                                   dtype=np.float64))
                    # Interpolate median observations
                    for i in med_id:
                        if var.upper()[0] == 'Z':
                            has_threshold, _, _ = detect_threshold(var[1:])
                            if has_threshold:
                                wet_threshold = parse_threshold(var[1:])
                            else:
                                wet_threshold = self.t2d_wetthr
                            mask_h = np.array(fldh_interp([pt[0] for pt in locs[i]],
                                                          [pt[1] for pt in locs[i]]).tolist(),
                                              dtype=np.float64)
                            self.Hx_inst[curr_time][var][i] = \
                               np.ma.median(np.ma.array(fld_interp([pt[0] for pt in locs[i]],
                                                                   [pt[1] for pt in locs[i]]).tolist(),
                                            mask=np.logical_or(np.isnan(mask_h), mask_h <= wet_threshold),
                                            dtype=np.float64))
                            del mask_h
                        else:
                            self.Hx_inst[curr_time][var][i] = \
                               np.nanmedian(np.array(fld_interp([pt[0] for pt in locs[i]],
                                                                [pt[1] for pt in locs[i]]).tolist(),
                                                     dtype=np.float64))
                    # Count flood observations
                    for i in flo_id:
                        if var.upper()[0] == 'H':
                            has_threshold, _, _ = detect_threshold(var[1:])
                        if has_threshold:
                            wet_threshold = parse_threshold(var[1:])
                        else:
                            wet_threshold = self.t2d_wetthr
                        mask_h = np.array(fld_interp([pt[0] for pt in locs[i]],
                                                     [pt[1] for pt in locs[i]]).tolist(),
                                          dtype=np.float64)
                        self.Hx_inst[curr_time][var][i] = \
                                    np.logical_and(~np.isnan(mask_h),mask_h > wet_threshold).sum() / \
                                    float(len(locs[i]))
                        del mask_h
                    del fld_interp
                    if var.upper()[0] == 'Z':
                        del fldh_interp

    def gather_obs(self):
        """
        Collect all the observed values on the overall master
        and update the observation input structure
        """
        if self.wmast and 'Mesh x' not in self.obs['Properties']:
            self.obs['Properties']['Mesh x'] = self.mesh_x
            self.obs['Properties']['Mesh y'] = self.mesh_y
            self.obs['Properties']['Mesh tri'] = self.mesh_tri

        if not self.sgl_run:
            if self.t2d_mast and not self.wmast:
                ldict = len(self.obs_gath)
                self.t2d_mcom.send(ldict, dest=0, tag=140871)
                if ldict > 0:
                    for tag, s in enumerate(self.obs_gath.keys()):
                        buff = {s: self.obs_gath[s]}
                        self.t2d_mcom.send(buff, dest=0, tag=tag)
            if self.wmast:
                obs_samples = deepcopy(self.obs_gath)
                for src in range(1, self.par_inst):
                    ldict = self.t2d_mcom.recv(source=src, tag=140871)
                    for tag in range(ldict):
                        buff = self.t2d_mcom.recv(source=src, tag=tag)
                        obs_samples.update(buff)
                for s in obs_samples:
                    for t in obs_samples[s]:
                        for v in obs_samples[s][t]:
                            treated_times = []
                            yval = obs_samples[s][t][v]
                            tima = np.array(self.obs_srt[t][v]['time'])
                            for time in self.obs_srt[t][v]['time']:
                                if time not in treated_times:
                                    self.obs[v][time]['Hx'][s, :] = deepcopy(yval[tima == time])
                                    treated_times.append(time)
                for v in self.obs.var_list():
                    for t in self.obs[v]:
                        if 'instr' not in self.obs[v][t]:
                            self.obs[v][t]['instr'] = ['in situ' for p in self.obs[v][t]['pos']]
                        self.obs[v][t]['Hx mean'] = self.obs[v][t]['Hx'].mean(0)
                        self.obs[v][t]['Hx anom'] = self.obs[v][t]['Hx'] - self.obs[v][t]['Hx mean']
                        self.obs[v][t]['Hx std'] = self.obs[v][t]['Hx'].std(0,ddof=1)
                        if 'val' in self.obs[v][t]:
                            self.obs[v][t]['Misfit'] = np.zeros(self.obs[v][t]['Hx'].shape,
                                                                dtype=np.float64)
                            for s in range(self.obs[v][t]['Hx'].shape[0]):
                                self.obs[v][t]['Misfit'][s, :] = np.array(self.obs[v][t]['val'],
                                                                          dtype=np.float64) -\
                                                                 self.obs[v][t]['Hx'][s, :]
                            self.obs[v][t]['Misfit mean'] = self.obs[v][t]['Misfit'].mean(0)
                            self.obs[v][t]['Misfit std'] = self.obs[v][t]['Misfit'].std(0,ddof=1)
                            if 'flag' in self.obs[v][t]:
                                self.obs[v][t]['flag'] = np.where(np.isnan(self.obs[v][t]['Misfit mean']),
                                                                  'discard', self.obs[v][t]['flag'])
                        if 'tru' in self.obs[v][t]:
                            self.obs[v][t]['Nature misfit'] = np.zeros(self.obs[v][t]['Hx'].shape,
                                                                       dtype=np.float64)
                            for s in range(self.obs[v][t]['Hx'].shape[0]):
                                self.obs[v][t]['Nature misfit'][s, :] = np.array(self.obs[v][t]['tru'],
                                                                                 dtype=np.float64) -\
                                                                        self.obs[v][t]['Hx'][s, :]
                            self.obs[v][t]['Nature misfit mean'] = self.obs[v][t]['Nature misfit'].mean(0)
                            self.obs[v][t]['Nature misfit std'] = self.obs[v][t]['Nature misfit'].std(0,ddof=1)
        else:
            if self.wmast:
                for t in self.Hx_inst:
                    for v in self.Hx_inst[t]:
                        treated_times = []
                        yval = self.Hx_inst[t][v]
                        tima = np.array(self.obs_srt[t][v]['time'])
                        for time in self.obs_srt[t][v]['time']:
                            if time not in treated_times:
                                self.obs[v][time]['Hx'][:] = deepcopy(yval[tima == time])
                                treated_times.append(time)
                for v in self.obs.var_list():
                    for t in self.obs[v]:
                        if 'instr' not in self.obs[v][t]:
                            self.obs[v][t]['instr'] = ['in situ' for p in self.obs[v][t]['pos']]
                        if 'val' in self.obs[v][t]:
                            self.obs[v][t]['Misfit'] = np.array(self.obs[v][t]['val'],
                                                                dtype=np.float64) - \
                                                       self.obs[v][t]['Hx']
                            if 'flag' in self.obs[v][t]:
                                self.obs[v][t]['flag'] = np.where(np.isnan(self.obs[v][t]['Misfit']),
                                                                  'discard', self.obs[v][t]['flag'])
                        if 'tru' in self.obs[v][t]:
                            self.obs[v][t]['Nature misfit'] = np.array(self.obs[v][t]['tru'],
                                                                       dtype=np.float64) - \
                                                              self.obs[v][t]['Hx']

    def apply_final_H(self):
        """
        Complete the observation operator output with instruments that need the information
        from the whole ensemble. It acts at the end on the run on stored fields.
        """
        if self.wmast:
            currtime = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
            print(f"{currtime} | START apply_final_H()")
                
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # Si l'on veut utiliser moins de proc pour la triangulation
        # une solution pour le faire est :
        # if self.fcomm == None:
        # 1: construire un outil de passage
        #   On grp les comm par noeuds: création du ncomm
        #   ncomm = self.wcomm.Split_type(MPI.COMM_TYPE_SHARED, self.wcomm.rank, MPI.INFO_NULL)
        #   nrank = ncomm.Get_rank() #to be check
        # 2: Cb on veut de proc par noeuds
        #   if nrank < 4: # on choisi 4 proc
        #       color = 1
        #   else:
        #       color = MPI.UNDEFINED
        #   ncomm = self.wcomm.Split(color, self.wcomm.rank) # On a des COMM et COMM_NULL
        #   nrank = ncomm.Get_rank() #to be check
        #   if nrank < self.ens_size :
        #       color = 1
        #   else:
        #       color = MPI.UNDEFINED
        #   self.fcomm = ncomm.Split(color, nrank)
        #   self.frank = self.fcomm.Get_rank()
        #   if self.fcomm != MPI.COMM_NULL:
        #       ...
        #       do_shrink = self.fcomm.bcast(do_shrink, root=0)
        #       ...
        #       
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                
        # QBS | 8 nov. 2023 | Test Parallelization
        # if self.wmast and self.has_obs_fields:
        if self.has_obs_fields:
            # QBS | 8 nov. 2023 | Test Parallelization
            #initialize variables for parallelization
            do_shrink = None
            epsilon = None
            # type_cv = None # "distance" or "functional"
            # obs_data infos
            obs_var_list= None
            obs_t_list = None

            # QBS | 8 nov. 2023 | Test Parallelization
            # First initialize variables and compute the buffer for the Chan-Vese algorithm
            if self.wmast:
                if 'Chan Vese' in self.obs['Properties']:
                    # if "type_cv" in self.obs['Properties']['Chan Vese']:
                    #     type_cv = self.obs['Properties']['Chan Vese']['type_cv']
                    # else:
                    #     type_cv = "distance"
                    if 'buffer' in self.obs['Properties']['Chan Vese']:
                        do_shrink = self.obs['Properties']['Chan Vese']['buffer'].lower() == 'to do'
                        if self.obs['Properties']['Chan Vese']['buffer'].lower() != 'not':
                            self.obs['Properties']['Chan Vese']['buffer'] = 'done'
                    else:
                        do_shrink = True
                        self.obs['Properties']['Chan Vese']['buffer'] = 'done'
                    if 'epsilon' in self.obs['Properties']['Chan Vese']:
                        epsilon = self.obs['Properties']['Chan Vese']['epsilon']
                    else:
                        self.obs['Properties']['Chan Vese']['epsilon'] = None
                        epsilon = None
                else:
                    do_shrink = True
                    epsilon = None
                    # type_cv = "distance"
                    self.obs['Properties']['Chan Vese'] = {'buffer': 'done', 'epsilon': None, 'type_cv':'distance'}


                obs_var_list = self.obs.var_list()
                obs_t_list = [self.obs.times_list(var) for var in obs_var_list]

            # QBS | 8 nov. 2023 | Test Parallelization
            # Update other processes
            do_shrink = self.wcomm.bcast(do_shrink, root=0)
            epsilon = self.wcomm.bcast(epsilon, root=0)
            # type_cv = self.wcomm.bcast(type_cv, root=0)
            # for obs loop
            obs_var_list = self.wcomm.bcast(obs_var_list, root=0)
            obs_t_list = self.wcomm.bcast(obs_t_list, root=0)


            # QBS | 8 nov. 2023 | Test Parallelization
            # Loop over all variables and times without using self.obs
            # for var in self.obs.var_list():
            #     for t in self.obs[var]:
            for vidx, var in enumerate(obs_var_list):
                for t in obs_t_list[vidx]:
                    if t < self.at0 or t > self.atf:
                        continue
                    
                    # QBS | 8 nov. 2023 | Test Parallelization
                    # initialize variables for parallelization
                    bounds_buffer = None
                    xx = None
                    yy = None
                    reshaped_xx = None
                    reshaped_yy = None
                    reshaped_obs = None
                    shape_grid = None
                    grid = None
                    epsi = None
                    # obs_data variables 
                    instrs = None
                    points = None
                    chv_id = None
                    wet_threshold = None
                    loc = None
                    binary = None

                    # QBS | 8 nov. 2023 | Test Parallelization
                    # Compute wet_threshold and data for self.obs
                    if self.wmast:
                        slot = self.obs[var][t]
                        instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                        points = np.array(slot['pos'])
                        chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                        for instr in np.asarray(instrs)[chv_id]:
                            if "functional" in instr:
                                loc = np.array(slot['loc'])
                                binary = np.array(slot['binary'])
                        
                        if len(chv_id) > 0:
                            trnd = self.dt * round(t / self.dt)
                            v = var.upper()[0]
                            if v not in self.out_fields:
                                raise ValueError("Variable not stored in fields for final_H "+v)
                            if trnd not in self.out_fields[v]:
                                raise ValueError("Time not stored in fields for final_H "+
                                                v+" "+str(t)+" rounded to "+str(trnd))
                            if var.upper()[0] == 'H':
                                has_threshold, _, _ = detect_threshold(var[1:])
                            if has_threshold:
                                wet_threshold = parse_threshold(var[1:])
                            else:
                                wet_threshold = self.t2d_wetthr
                                
                            # QBS | 8 nov. 2023 | Test Parallelization
                            # Create boundary buffer used in buffer computation

                            # Get grid and mesh information
                            if "chan vese functional" in np.asarray(instrs)[chv_id]:
                                xx = [p[0] for p in loc[chv_id][0]]
                                yy = [p[1] for p in loc[chv_id][0]]
                            else:
                                xx = [p[0] for p in np.array(points)[chv_id]]
                                yy = [p[1] for p in np.array(points)[chv_id]]
                                
                            if do_shrink:
                                shape_grid = (len(list(set(yy))), len(list(set(xx))))
                                x_step = int((max(xx) - min(xx)) / shape_grid[1]) + 1
                                y_step = int((max(yy) - min(yy)) / shape_grid[0]) + 1
                                epsi = (x_step + y_step) / 2
                                grid = (xx, yy)
                                reshaped_xx  = np.array(xx).reshape(shape_grid)
                                reshaped_yy  = np.array(yy).reshape(shape_grid)
                                if "chan vese functional" in np.asarray(instrs)[chv_id]:
                                    reshaped_obs = np.array(binary[chv_id]).reshape(shape_grid)
                                else:
                                    reshaped_obs = np.array(slot['val'][chv_id]).reshape(shape_grid)

                                #Get mesh delineation for buffering filter
                                poly_bounds, _, _ = delineation_res2d_bounds(
                                    self.t2d_mtri,
                                    self.mesh_x,
                                    self.mesh_y
                                    )
                                bounds_buffer = poly_bounds.exterior.buffer(epsi*2)
                    
                    # QBS | 8 nov. 2023 | Test Parallelization
                    # Update other processes
                    instrs = self.wcomm.bcast(instrs, root=0)
                    points = self.wcomm.bcast(points, root=0)
                    wet_threshold = self.wcomm.bcast(wet_threshold, root=0)
                    chv_id = self.wcomm.bcast(chv_id, root=0)
                    # for buffer
                    bounds_buffer = self.wcomm.bcast(bounds_buffer, root=0)
                    grid = self.wcomm.bcast(grid, root=0)
                    epsi = self.wcomm.bcast(epsi, root=0)
                    shape_grid = self.wcomm.bcast(shape_grid, root=0)                    
                    xx = self.wcomm.bcast(xx, root=0)
                    yy = self.wcomm.bcast(yy, root=0)
                    reshaped_xx = self.wcomm.bcast(reshaped_xx, root=0)
                    reshaped_yy = self.wcomm.bcast(reshaped_yy, root=0)
                    reshaped_obs = self.wcomm.bcast(reshaped_obs, root=0)
                    grid = self.wcomm.bcast(grid, root=0)
                    loc = self.wcomm.bcast(loc, root=0)
                    binary = self.wcomm.bcast(binary, root=0)
                    self.mesh_x = self.wcomm.bcast(self.mesh_x, root=0)
                    self.mesh_y = self.wcomm.bcast(self.mesh_y, root=0)
                    self.mesh_tri = self.wcomm.bcast(self.mesh_tri, root=0)
                    
                    self.t2d_mtri = mtri.Triangulation(self.mesh_x, self.mesh_y, self.mesh_tri)
                    
                    
                    if len(chv_id) > 0:
                        if "chan vese functional" not in np.asarray(instrs)[chv_id]:
                            #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                            # QBS | START - "functional" not in instrs[chv_id]
                            if self.sgl_run:
                                # QBS | 8 nov. 2023 | Test Parallelization
                                # add condition on wmast, only wmast is doing the job for a single run
                                if self.wmast:
                                    field = self.out_fields[v][trnd]['Values']
                                    fld_interp = mtri.LinearTriInterpolator(self.t2d_mtri, field)

                                    #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                                    # START | CHAN-VESE IMPLEMENTATION sgl_run
                                    # Maybe to be added in a function with call
                                    # (to shrink size of this function)
                                    levelset = np.array(fld_interp(xx, yy).tolist(),
                                                        dtype=np.float64) - wet_threshold # equivalent with mask_h
                                    if do_shrink:
                                        # Compute floodextent front from models output
                                        front_geoms = []
                                        cont = plt.contour(reshaped_xx, reshaped_yy, levelset, levels=[0])
                                        front_geoms.append(get_linestring_from_contour(cont, min_length=3))
                                        plt.close()
                                        del cont

                                        # Compute true floodextent front
                                        true_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                                reshaped_obs, levels=[0])
                                        true_linestrings = get_linestring_from_contour(true_cont, min_length=3)
                                        plt.close()
                                        del true_cont
                                        front_geoms.append(true_linestrings)

                                        # Merge all linearRing to do the buffer
                                        list_fronts = list(itertools.chain(*front_geoms))
                                        multi_line = geometry.MultiLineString(list_fronts)

                                        # Buffer computation
                                        multi_buffer = []
                                        for line in multi_line.geoms:
                                            try:
                                                #split line with buffer from mesh delineation
                                                split_line = ops.split(line, bounds_buffer)
                                                #Keep only lines outside buffer
                                                for ll in split_line.geoms:
                                                    if ll.within(bounds_buffer):
                                                        continue
                                                    multi_buffer.append(ll.buffer(epsi*2))
                                            #old:
                                            # except ValueError as e:
                                            #    print(e)
                                            except ValueError as e:
                                                # Error : Input geometry segment overlaps with the splitter.
                                                # Solution pas très propre et temporaire...
                                                print('Before translation ', e)
                                                lline = affinity.translate(line, yoff = 0.0001, xoff = 0.0001)
                                                try:
                                                    split_line = ops.split(lline, bounds_buffer)
                                                    for l in split_line.geoms:
                                                        ll = affinity.translate(l, yoff = -0.0001, xoff = -0.0001)
                                                        if ll.within(bounds_buffer):
                                                            continue
                                                        multi_buffer.append(ll.buffer(epsi*2))
                                                except ValueError as e:
                                                    print('after translation ', e)

                                        #Merge all buffered lines
                                        glob_buff = ops.unary_union(multi_buffer)

                                        # Select point within buffered front
                                        selected_pts = points_within_poly(glob_buff, grid).flatten()
                                        selection = selected_pts == 1
                                        print('number of point selected within buffer: ', \
                                            np.unique(selected_pts, return_counts=True))

                                        # Shrinking to the buffer size chan-vese data in EnsObs object
                                        lst_to_shrink = list(slot.keys())
                                        for f in lst_to_shrink:
                                            v = deepcopy(np.asarray(slot[f]))
                                            if len(v.shape) == 2: #pos ou loc
                                                tmp = v[chv_id, :]
                                            else:
                                                tmp = v[chv_id]
                                            slot[f] = np.delete(slot[f], chv_id)
                                            if slot[f].shape[0] == 0:
                                                slot[f] = tmp[selection]
                                            else:
                                                slot[f] = np.append(slot[f], tmp[selection])
                                            del tmp
                                    else:
                                        selected_pts = np.ones((len(chv_id)),dtype=np.int32)
                                        selection = np.full_like(selected_pts,True,dtype=bool)
                                        
                                    instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                                    points = slot['pos']
                                    chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                                    
                                    #######################
                                    # Chan-Vese computation
                                    
                                    slot['Hx'][chv_id] = deepcopy(levelset[selection])
                                    if 'val' in slot:
                                        # Compute Chan-Vese discrepancy
                                        dp, dn, _, _ = calc_discrepancy(
                                            levelset[selection],
                                            np.array(slot['val'][chv_id], dtype=np.int8), # Need to be binary
                                            epsilon
                                            )
                                        slot['Misfit'][chv_id] = dp + dn

                                    if 'tru' in slot:
                                        dp, dn, _, _ = calc_discrepancy(
                                            levelset[selection],
                                            np.array(slot['tru'][chv_id], dtype=np.int8), # Need to be binary
                                            epsilon
                                            )
                                        slot['Nature misfit'][chv_id] = dp + dn
                                    
                                    # Some cleaning
                                    if do_shrink:
                                        del list_fronts, front_geoms, true_linestrings, multi_line
                                        del glob_buff, multi_buffer, bounds_buffer
                                    del selected_pts, selection
                                    if 'val' in slot or 'tru' in slot:
                                        del dn, dp
                                    del levelset
                                    # END sgl_run
                                    #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-

                            # QBS | 8 nov. 2023 | Test Parallelization
                            # Ici tout est parallelisé jusqu'à l'étape finale de la création du buffer, ensuite c'est le master qui reprend la main
                            else:
                                # QBS + AP | 8 nov. 2023 | Test Parallelization
                                ens_field_split = None
                                ens_field = None
                                if self.wmast:
                                    ## ens_field = self.out_fields[v][trnd]['Ensemble'] #découper ens_field de manière logique
                                    ens_field_split = np.array_split(self.out_fields[v][trnd]['Ensemble'], self.wsize, axis=0)
                                ens_field = self.wcomm.scatter(ens_field_split, root=0)
                                #ens_field_loc est rempli par le scatter_v

                                #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                                # START | CHAN-VESE IMPLEMENTATION ensemble_run
                                # QBS + AP | 8 nov. 2023 | Test Parallelization
                                ens_loc_size = ens_field.shape[0] # Work on a local section of the ensemble
                                # ens_levelset = np.empty((self.ens_size, len(xx)), dtype=np.float64)
                                ens_levelset = np.empty((ens_loc_size, len(xx)), dtype=np.float64)
                                if do_shrink:
                                    front_geoms = [] # will contains all front linestrings
                                for s, member_field in enumerate(ens_field):
                                    fld_interp = mtri.LinearTriInterpolator(self.t2d_mtri, member_field)
                                    ens_levelset[s, :] = np.array(fld_interp(xx, yy).tolist(),
                                                        dtype=np.float64) - wet_threshold # equivalent with mask_h
                                    if do_shrink:
                                        # Compute floodextent front from models output
                                        reshaped_levelset = ens_levelset[s, :].reshape(shape_grid)
                                        mb_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                            reshaped_levelset, levels=[0])
                                        front_geoms.append(get_linestring_from_contour(mb_cont)) #front_geom_loc
                                        plt.close()
                                        del mb_cont

                                if do_shrink:
                                    # Compute true floodextent front
                                    true_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                            reshaped_obs, levels=[0])
                                    true_linestrings = get_linestring_from_contour(true_cont)
                                    plt.close()
                                    del true_cont
                                    front_geoms.append(true_linestrings)

                                    # Merge all linearRing to do the buffer
                                    list_fronts = list(itertools.chain(*front_geoms))
                                    multi_line = geometry.MultiLineString(list_fronts)

                                    # Buffer computation
                                    multi_buffer = [] #list of shapely polygones
                                    for line in multi_line.geoms:
                                        try:
                                            #split line with buffer from mesh delineation
                                            split_line = ops.split(line, bounds_buffer)
                                            #Keep only lines outside the boundary buffer
                                            for ll in split_line.geoms:
                                                if ll.within(bounds_buffer):
                                                    continue
                                                multi_buffer.append(ll.buffer(epsi*2))
                                        except ValueError as e: #if line is not splitable
                                            # Error : Input geometry segment overlaps with the splitter.
                                            # Solution pas très propre et temporaire...
                                            # print('Before translation ', e)
                                            lline = affinity.translate(line, yoff = 0.0001, xoff = 0.0001)
                                            try:
                                                split_line = ops.split(lline, bounds_buffer)
                                                for l in split_line.geoms:
                                                    ll = affinity.translate(l, yoff = -0.0001, xoff = -0.0001)
                                                    if ll.within(bounds_buffer):
                                                        continue
                                                    multi_buffer.append(ll.buffer(epsi*2))
                                            except ValueError as e:
                                                pass
                                                # print('after translation ', e)

                                    # QBS + AP | 8 nov. 2023 | Test Parallelization
                                    # gather du multi_buffer
                                    multi_buffer = self.wcomm.gather(multi_buffer, root=0)
                                    ens_levelset = self.wcomm.gather(ens_levelset, root=0)

                                    # QBS | 8 nov. 2023 | Test Parallelization
                                    # seul le master travail maintenant et jusqu'a la fin
                                    if self.wmast:
                                        #remove empty list
                                        multi_buffer = [x for x in multi_buffer if len(x) > 0]
                                        ens_levelset = [x for x in ens_levelset if len(x) > 0]
                                        
                                        #flatten list
                                        multi_buffer = deepcopy(list(itertools.chain(*multi_buffer)))
                                        ens_levelset = deepcopy(list(itertools.chain(*ens_levelset)))
                                        
                                        #Merge all buffered lines
                                        glob_buff = ops.unary_union(multi_buffer)

                                        #QBS: Test pour un buffer contraint dans une zone d'analyse
                                        # analysis_area = geometry.Polygon([(0,11000),(0,12000),(500,12000),(500,11000)])
                                        # glob_buff = glob_buff.intersection(analysis_area)
                                        # if isinstance(glob_buff, geometry.Polygon):
                                        #     glob_buff = geometry.MultiPolygon([glob_buff])

                                        # Select point within buffered front
                                        selected_pts = points_within_poly(glob_buff, grid).flatten()
                                        selection = selected_pts == 1
                                        print('number of point selected within buffer: ', \
                                            np.unique(selected_pts, return_counts=True))

                                        # Shrinking to the buffer size chan-vese data in EnsObs object
                                        lst_to_shrink = list(slot.keys())
                                        for f in lst_to_shrink:
                                            # For single data, we need to shrink the data
                                            if f in ['pos', 'instr', 'val', 'tru', 'flag'] or 'mean' in f or 'std' in f:
                                                v = deepcopy(np.asarray(slot[f]))
                                                if len(v.shape) == 2:
                                                    tmp = v[chv_id, :]
                                                else:
                                                    tmp = v[chv_id]
                                                del v

                                                slot[f] = np.delete(slot[f], chv_id, axis=0)
                                                if slot[f].shape[0] == 0: #if empty
                                                    slot[f] = deepcopy(tmp[selection])
                                                else:
                                                    slot[f] = np.append(slot[f], deepcopy(tmp[selection]), axis=0)
                                                del tmp
                                            else:
                                                # For ensemble data, we need to shrink the data for each member
                                                tmp = deepcopy(np.array(slot[f])[:, chv_id])
                                                slot[f] = np.delete(slot[f], chv_id, axis=1)
                                                if slot[f].shape[1] == 0: #if empty
                                                    slot[f] = deepcopy(tmp[:, selection])
                                                else:
                                                    slot[f] = np.append(slot[f], deepcopy(tmp[selection]), axis=1)
                                                del tmp   
                                    
                                else:
                                    # QBS + AP | 8 nov. 2023 | Test Parallelization
                                    # gather du multi_buffer
                                    ens_levelset = self.wcomm.gather(ens_levelset, root=0)
                                    
                                    if self.wmast:
                                        #remove empty list
                                        ens_levelset = [x for x in ens_levelset if len(x) > 0]
                                        
                                        #flatten list
                                        ens_levelset = deepcopy(list(itertools.chain(*ens_levelset)))
                                        
                                        selected_pts = np.ones((len(chv_id)),dtype=np.int32)
                                        selection = np.full_like(selected_pts,True,dtype=bool)
                                        
                                # QBS | 8 nov. 2023 | Test Parallelization
                                if self.wmast:
                                    instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                                    points = slot['pos']
                                    chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]

                                    #######################
                                    # Chan-Vese computation
                                    Hx_selected = np.empty(
                                        (self.ens_size, selected_pts[selection].shape[0]),
                                        dtype=np.float64
                                        )
                                    for s, member_levelset in enumerate(ens_levelset):
                                        Hx_selected[s, :] = deepcopy(member_levelset[selection])

                                    slot['Hx'][:, chv_id] = deepcopy(Hx_selected)
                                    #AP slot['Hx mean'][chv_id] = np.heaviside(Hx_selected.mean(axis = 0),0)
                                    slot['Hx mean'][chv_id] = deepcopy(
                                        np.heaviside(
                                            np.heaviside(Hx_selected,0).mean(axis = 0)-0.5,0
                                            )
                                        )
                                    for s, Hx_member in enumerate(Hx_selected):
                                        dp, dn, _, _ = calc_discrepancy(
                                            Hx_member,
                                            slot['Hx mean'][chv_id],
                                            epsilon
                                            )
                                        slot['Hx anom'][s, chv_id] = deepcopy(dn + dp)
                                        
                                        if 'val' in slot:
                                            val_selected = np.array(slot['val'][chv_id], dtype=np.int8)
                                            dp, dn, c1, c0 = calc_discrepancy(Hx_member, val_selected, epsilon)
                                            slot['Misfit'][s, chv_id] = deepcopy(dn + dp)
                                            slot['C0'][s, chv_id] = deepcopy(c0)
                                            slot['C1'][s, chv_id] = deepcopy(c1)
                                            slot['dn'][s, chv_id] = deepcopy(dn)
                                            slot['dp'][s, chv_id] = deepcopy(dp)
                                                
                                        if 'tru' in slot:
                                            tru_selected = np.array(slot['tru'][chv_id], dtype=np.int8)
                                            dp, dn, _, _ = calc_discrepancy(Hx_member, tru_selected, epsilon)
                                            slot['Nature misfit'][s, chv_id] = deepcopy(dn + dp)

                                    if 'val' in slot:
                                        val_selected = np.array(slot['val'][chv_id], dtype=np.int8)
                                        dp, dn, _, _ = calc_discrepancy(slot['Hx mean'][chv_id], val_selected, epsilon)
                                        slot['Misfit mean'][chv_id] = deepcopy(dn + dp)
                                        slot['Misfit std'][chv_id] =  deepcopy(slot['Misfit'][:,chv_id].std(0,ddof=1))

                                    if 'tru' in slot:
                                        slot['Nature misfit mean'][chv_id] = deepcopy(slot['Nature misfit'][:,chv_id].mean(0))
                                        slot['Nature misfit std'][chv_id] =  deepcopy(slot['Nature misfit'][:,chv_id].std(0,ddof=1))
                                    
                                    # Some cleaning
                                    if do_shrink:
                                        del list_fronts, front_geoms, true_linestrings, multi_line
                                        del glob_buff, multi_buffer, bounds_buffer
                                    del Hx_selected, ens_levelset
                                    if 'val' in slot or 'tru' in slot:
                                        del dn, dp
                                    # end ensemble_run
                                    
                                # QBS | 8 nov. 2023 | Test Parallelization                            
                                if not self.wmast:
                                    if not self.t2d_mast:
                                        del self.mesh_x, self.mesh_y, self.mesh_tri
                                        del self.t2d_mtri
                                        gc.collect()
                                        self.mesh_x = None
                                        self.mesh_y = None
                                        self.mesh_tri = None
                                        self.t2d_mtri = -1
                                    # obs_data variables 
                                    del ens_field
                                    del instrs, points, chv_id, wet_threshold
                                    del bounds_buffer, xx, yy
                                    del reshaped_xx, reshaped_yy, reshaped_obs, shape_grid
                                    del grid, epsi
                                gc.collect()
                            # QBS | END - type_cv == "distance"
                            #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-  
                        else:
                            #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                            # QBS | START - "functional" in instrs
                            if self.sgl_run:
                                # QBS | 8 nov. 2023 | Test Parallelization
                                # add condition on wmast, only wmast is doing the job for a single run
                                if self.wmast:
                                    field = self.out_fields[v][trnd]['Values']
                                    fld_interp = mtri.LinearTriInterpolator(self.t2d_mtri, field)

                                    #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                                    # START | CHAN-VESE IMPLEMENTATION sgl_run
                                    # Maybe to be added in a function with call
                                    # (to shrink size of this function)
                                    levelset = np.array(fld_interp(xx, yy).tolist(),
                                                        dtype=np.float64) - wet_threshold # equivalent with mask_h
                                    if do_shrink:
                                        # Compute floodextent front from models output
                                        front_geoms = []
                                        cont = plt.contour(reshaped_xx, reshaped_yy, levelset, levels=[0])
                                        front_geoms.append(get_linestring_from_contour(cont, min_length=3))
                                        plt.close()
                                        del cont

                                        # Compute true floodextent front
                                        true_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                                reshaped_obs, levels=[0])
                                        true_linestrings = get_linestring_from_contour(true_cont, min_length=3)
                                        plt.close()
                                        del true_cont
                                        front_geoms.append(true_linestrings)

                                        # Merge all linearRing to do the buffer
                                        list_fronts = list(itertools.chain(*front_geoms))
                                        multi_line = geometry.MultiLineString(list_fronts)

                                        # Buffer computation
                                        multi_buffer = []
                                        for line in multi_line.geoms:
                                            try:
                                                #split line with buffer from mesh delineation
                                                split_line = ops.split(line, bounds_buffer)
                                                #Keep only lines outside buffer
                                                for ll in split_line.geoms:
                                                    if ll.within(bounds_buffer):
                                                        continue
                                                    multi_buffer.append(ll.buffer(epsi*2))
                                            #old:
                                            # except ValueError as e:
                                            #    print(e)
                                            except ValueError as e:
                                                # Error : Input geometry segment overlaps with the splitter.
                                                # Solution pas très propre et temporaire...
                                                print('Before translation ', e)
                                                lline = affinity.translate(line, yoff = 0.0001, xoff = 0.0001)
                                                try:
                                                    split_line = ops.split(lline, bounds_buffer)
                                                    for l in split_line.geoms:
                                                        ll = affinity.translate(l, yoff = -0.0001, xoff = -0.0001)
                                                        if ll.within(bounds_buffer):
                                                            continue
                                                        multi_buffer.append(ll.buffer(epsi*2))
                                                except ValueError as e:
                                                    print('after translation ', e)

                                        #Merge all buffered lines
                                        glob_buff = ops.unary_union(multi_buffer)

                                        # Select point within buffered front
                                        selected_pts = points_within_poly(glob_buff, grid).flatten()
                                        selection = selected_pts == 1
                                        print('number of point selected within buffer: ', \
                                            np.unique(selected_pts, return_counts=True))

                                        # Shrinking to the buffer size chan-vese data in EnsObs object
                                        lst_to_shrink = ['loc', 'binary']
                                        for f in lst_to_shrink:
                                            tmp = deepcopy(np.asarray(slot[f][chv_id])[0])
                                            slot[f] = np.delete(slot[f], chv_id)
                                            if slot[f].shape[0] == 0:
                                                slot[f] = tmp[selection]
                                            else:
                                                slot[f] = np.append(slot[f], tmp[selection])
                                            del tmp
                                    else:
                                        selected_pts = np.ones((len(binary[chv_id])),dtype=np.int32)
                                        selection = np.full_like(selected_pts,True,dtype=bool)
                                        
                                    instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                                    chv_id = [i for i in range(len(points)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                                    loc = np.array(slot['loc'])[chv_id]
                                    binary = np.array(slot['binary'])[chv_id]
                                    
                                    #######################
                                    # Chan-Vese computation
                                    
                                    slot['Hx'][chv_id] = 0
                                    if 'val' in slot:
                                        # Compute Chan-Vese functional
                                        cv = calc_functional(
                                            levelset[selection],
                                            np.asarray(binary[selection], dtype=np.int8), # Need to be binary
                                            epsilon
                                            )
                                        slot['Misfit'][chv_id] = cv

                                    if 'tru' in slot:
                                        cv = calc_functional(
                                            levelset[selection],
                                            np.array(slot['tru'][chv_id][selection], dtype=np.int8), # Need to be binary
                                            epsilon
                                            )
                                        slot['Nature misfit'][chv_id] = cv
                                    
                                    
                                    # Some cleaning
                                    if do_shrink:
                                        del list_fronts, front_geoms, true_linestrings, multi_line
                                        del glob_buff, multi_buffer, bounds_buffer
                                    del selected_pts, selection
                                    if 'val' in slot or 'tru' in slot:
                                        del dn, dp
                                    del levelset
                                    # END sgl_run
                                    #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-

                            # QBS | 8 nov. 2023 | Test Parallelization
                            # Ici tout est parallelisé jusqu'à l'étape finale de la création du buffer, ensuite c'est le master qui reprend la main
                            else:
                                # QBS + AP | 8 nov. 2023 | Test Parallelization
                                ens_field_split = None
                                ens_field = None
                                if self.wmast:
                                    ## ens_field = self.out_fields[v][trnd]['Ensemble'] #découper ens_field de manière logique
                                    ens_field_split = np.array_split(self.out_fields[v][trnd]['Ensemble'], self.wsize, axis=0)
                                ens_field = self.wcomm.scatter(ens_field_split, root=0)
                                #ens_field_loc est rempli par le scatter_v

                                #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-
                                # START | CHAN-VESE IMPLEMENTATION ensemble_run
                                # QBS + AP | 8 nov. 2023 | Test Parallelization
                                ens_loc_size = ens_field.shape[0] # Work on a local section of the ensemble
                                # ens_levelset = np.empty((self.ens_size, len(xx)), dtype=np.float64)
                                ens_levelset = np.empty((ens_loc_size, len(xx)), dtype=np.float64)
                                if do_shrink:
                                    front_geoms = [] # will contains all front linestrings
                                for s, member_field in enumerate(ens_field):
                                    fld_interp = mtri.LinearTriInterpolator(self.t2d_mtri, member_field)
                                    ens_levelset[s, :] = np.array(fld_interp(xx, yy).tolist(),
                                                        dtype=np.float64) - wet_threshold # equivalent with mask_h
                                    if do_shrink:
                                        # Compute floodextent front from models output
                                        reshaped_levelset = ens_levelset[s, :].reshape(shape_grid)
                                        mb_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                            reshaped_levelset, levels=[0])
                                        front_geoms.append(get_linestring_from_contour(mb_cont)) #front_geom_loc
                                        plt.close()
                                        del mb_cont

                                if do_shrink:
                                    # Compute true floodextent front
                                    true_cont = plt.contour(reshaped_xx, reshaped_yy,
                                                            reshaped_obs, levels=[0])
                                    true_linestrings = get_linestring_from_contour(true_cont)
                                    plt.close()
                                    del true_cont
                                    front_geoms.append(true_linestrings)

                                    # Merge all linearRing to do the buffer
                                    list_fronts = list(itertools.chain(*front_geoms))
                                    multi_line = geometry.MultiLineString(list_fronts)

                                    # Buffer computation
                                    multi_buffer = [] #list of shapely polygones
                                    for line in multi_line.geoms:
                                        try:
                                            #split line with buffer from mesh delineation
                                            split_line = ops.split(line, bounds_buffer)
                                            #Keep only lines outside the boundary buffer
                                            for ll in split_line.geoms:
                                                if ll.within(bounds_buffer):
                                                    continue
                                                multi_buffer.append(ll.buffer(epsi*2))
                                        except ValueError as e: #if line is not splitable
                                            # Error : Input geometry segment overlaps with the splitter.
                                            # Solution pas très propre et temporaire...
                                            # print('Before translation ', e)
                                            lline = affinity.translate(line, yoff = 0.0001, xoff = 0.0001)
                                            try:
                                                split_line = ops.split(lline, bounds_buffer)
                                                for l in split_line.geoms:
                                                    ll = affinity.translate(l, yoff = -0.0001, xoff = -0.0001)
                                                    if ll.within(bounds_buffer):
                                                        continue
                                                    multi_buffer.append(ll.buffer(epsi*2))
                                            except ValueError as e:
                                                pass
                                                # print('after translation ', e)

                                    # QBS + AP | 8 nov. 2023 | Test Parallelization
                                    # gather du multi_buffer
                                    multi_buffer = self.wcomm.gather(multi_buffer, root=0)
                                    ens_levelset = self.wcomm.gather(ens_levelset, root=0)

                                    # QBS | 8 nov. 2023 | Test Parallelization
                                    # seul le master travail maintenant et jusqu'a la fin
                                    if self.wmast:
                                        #remove empty list
                                        multi_buffer = [x for x in multi_buffer if len(x) > 0]
                                        ens_levelset = [x for x in ens_levelset if len(x) > 0]
                                        
                                        #flatten list
                                        multi_buffer = deepcopy(list(itertools.chain(*multi_buffer)))
                                        ens_levelset = deepcopy(list(itertools.chain(*ens_levelset)))
                                        
                                        #Merge all buffered lines
                                        glob_buff = ops.unary_union(multi_buffer)

                                        #QBS: Test pour un buffer contraint dans une zone d'analyse
                                        # analysis_area = geometry.Polygon([(0,11000),(0,12000),(500,12000),(500,11000)])
                                        # glob_buff = glob_buff.intersection(analysis_area)
                                        # if isinstance(glob_buff, geometry.Polygon):
                                        #     glob_buff = geometry.MultiPolygon([glob_buff])

                                        # Select point within buffered front
                                        selected_pts = points_within_poly(glob_buff, grid).flatten()
                                        selection = selected_pts == 1
                                        print('number of point selected within buffer: ', \
                                            np.unique(selected_pts, return_counts=True))

                                        # Shrinking to the buffer size chan-vese data in EnsObs object
                                        lst_to_shrink =  ['loc', 'binary']
                                        for f in lst_to_shrink:
                                            # For single data, we need to shrink the data
                                            if f not in slot.keys(): continue
                                            tmp = deepcopy(np.asarray(slot[f])[chv_id][0])

                                            slot[f] = np.delete(slot[f], chv_id, axis=0)
                                            if slot[f].shape[0] == 0: #if empty
                                                slot[f] = np.array([deepcopy(tmp[selection])])
                                            else:
                                                slot[f] = np.append(slot[f], [deepcopy(tmp[selection])], axis=0)
                                            del tmp
                                    
                                else:
                                    # QBS + AP | 8 nov. 2023 | Test Parallelization
                                    # gather du multi_buffer
                                    ens_levelset = self.wcomm.gather(ens_levelset, root=0)
                                    
                                    if self.wmast:
                                        #remove empty list
                                        ens_levelset = [x for x in ens_levelset if len(x) > 0]
                                        
                                        #flatten list
                                        ens_levelset = deepcopy(list(itertools.chain(*ens_levelset)))
                                        
                                        selected_pts = np.ones((len(chv_id)),dtype=np.int32)
                                        selection = np.full_like(selected_pts,True,dtype=bool)
                                        
                                # QBS | 8 nov. 2023 | Test Parallelization
                                if self.wmast:
                                    instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                                    chv_id = [i for i in range(len(instrs)) if 'chan' in instrs[i] or 'front' in instrs[i]]
                                    points = np.array(slot['pos'])[chv_id]
                                    loc = np.array(slot['loc'])[chv_id]
                                    binary = np.array(slot['binary'])[chv_id]

                                    #######################
                                    # Chan-Vese computation
                                    Hx_selected = np.empty(
                                        (self.ens_size, selected_pts[selection].shape[0]),
                                        dtype=np.float64
                                        )
                                    for s, member_levelset in enumerate(ens_levelset):
                                        Hx_selected[s, :] = deepcopy(member_levelset[selection])

                                    slot['Hx'][:, chv_id] = np.transpose(np.array([deepcopy(Hx_selected)]), (1,0,2))
                                    #AP slot['Hx mean'][chv_id] = np.heaviside(Hx_selected.mean(axis = 0),0)
                                    slot['Hx mean'][chv_id] = deepcopy(
                                        np.heaviside(
                                            np.heaviside(Hx_selected,0).mean(axis = 0)-0.5,0
                                            )
                                        )
                                    for s, Hx_member in enumerate(Hx_selected):
                                        cv = calc_functional(
                                            Hx_member,
                                            slot['Hx mean'][chv_id][0],
                                            epsilon
                                            )
                                        slot['Hx anom'][s, chv_id] = cv
                                        
                                        if 'val' in slot:
                                            val_selected = np.array(slot['binary'][chv_id][selection], dtype=np.int8)
                                            cv = calc_functional(Hx_member, val_selected, epsilon)
                                            slot['Misfit'][s, chv_id] = cv
                                                
                                        if 'tru' in slot:
                                            tru_selected = np.array(slot['tru'][chv_id][selection], dtype=np.int8)
                                            cv = calc_functional(Hx_member, tru_selected, epsilon)
                                            slot['Nature misfit'][s, chv_id] = cv

                                    if 'val' in slot:
                                        val_selected = np.array(slot['binary'][chv_id], dtype=np.int8)
                                        cv = calc_functional(slot['Hx mean'][chv_id], val_selected, epsilon)
                                        slot['Misfit mean'][chv_id] = cv
                                        slot['Misfit std'][chv_id] =  deepcopy(slot['Misfit'][:,chv_id].std(0,ddof=1))

                                    if 'tru' in slot:
                                        slot['Nature misfit mean'][chv_id] = deepcopy(slot['Nature misfit'][:,chv_id].mean(0))
                                        slot['Nature misfit std'][chv_id] =  deepcopy(slot['Nature misfit'][:,chv_id].std(0,ddof=1))
                                    
                                    # Some cleaning
                                    if do_shrink:
                                        del list_fronts, front_geoms, true_linestrings, multi_line
                                        del glob_buff, multi_buffer, bounds_buffer
                                    del Hx_selected, ens_levelset
                                    if 'val' in slot or 'tru' in slot:
                                        del cv
                                    # end ensemble_run
                                    
                                # QBS | 8 nov. 2023 | Test Parallelization                            
                                if not self.wmast:
                                    if not self.t2d_mast:
                                        del self.mesh_x, self.mesh_y, self.mesh_tri
                                        del self.t2d_mtri
                                        gc.collect()
                                        self.mesh_x = None
                                        self.mesh_y = None
                                        self.mesh_tri = None
                                        self.t2d_mtri = -1
                                    # obs_data variables 
                                    if loc is not None:
                                        del loc
                                    if binary is not None:
                                        del binary
                                    del ens_field
                                    del instrs, points, chv_id, wet_threshold
                                    del bounds_buffer, xx, yy
                                    del reshaped_xx, reshaped_yy, reshaped_obs, shape_grid
                                    del grid, epsi
                                gc.collect()
                            # QBS | END - type_cv == "functional"
                            #+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-  
                    
            if not self.wmast:            
                # obs_data infos
                del obs_var_list, obs_t_list, do_shrink, epsilon
        
            
        if self.wmast and self.log_lvl == 'DEBUG':
            print('DEBUG:Telemac2DStudy: Output observations')
            for v in self.obs.var_list():
                print("'{}':".format(v))
                for t in sorted(self.obs[v].keys()):
                    print("   {:4.0f}:".format(t))
                    for f in self.obs[v][t]:
                        print("          {}:".format(f), self.obs[v][t][f])
        
        # QBS | 8 nov. 2023 | Test Parallelization
        # Clean the memory
        gc.collect()
        
        if self.wmast:
            currtime = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
            print(f"{currtime} | END apply_final_H()")
        
        self.soft_Barrier()

    def store_output(self):
        """
        Move the selafin, restart and listing files to the results storage directory
        """
        if self.t2d_mast:
            # Move the selafin and standard output
            shutil.move(self.t2d_resf, os.path.join(self.t2d_ress, self.t2d_resf))
            if self.t2d_rstf is not None:
                shutil.move(self.t2d_rstf, os.path.join(self.t2d_ress, self.t2d_rstf))
            for f_log in glob.iglob('PE*-00000.LOG'):
                shutil.move(f_log, os.path.join(self.t2d_ress, f_log))

    def plot_field(self, v, field, curr_time, mean_plot=False, std_plot=False):
        """
        Plot the final state of the required variable in a pdf file
        @param v         (str)   field identifier
        @param field     (array) values of the field to be plotted
        @param curr_time (float) time stamp (current simulation time)
        @param mean_plot (bool)  switch for ensemble mean plots
        @param std_plot  (bool)  switch for ensemble st dev plots
        """
        if self.t2d_mast:
            for fmt in ('pdf', 'png'):
                keyplot = fmt + ' plots'
                plot_switch = keyplot in self.settings
                if plot_switch:
                    plot_switch = self.settings[keyplot]
                plot_switch = plot_switch and keyplot in self.in_fields[v]
                if plot_switch:
                    if mean_plot:
                        mean_switch = 'plot mean' in self.in_fields[v][keyplot]
                        if mean_switch:
                            mean_switch = self.in_fields[v][keyplot]['plot mean']
                        plot_switch = mean_switch
                    if std_plot:
                        std_switch = 'plot std' in self.in_fields[v][keyplot]
                        if std_switch:
                            std_switch = self.in_fields[v][keyplot]['plot std']
                        plot_switch = std_switch
                if plot_switch:
                    if fmt == 'pdf':
                        fig, ax = plt.subplots(1, 1, figsize=(8, 5.8), dpi=300)
                    if fmt == 'png':
                        fig, ax = plt.subplots(1, 1, figsize=(8, 5.8), dpi=144)

                    if 'vmin' in self.in_fields[v][keyplot]:
                        vmin = self.in_fields[v][keyplot]['vmin']
                    else:
                        vmin = None
                    if std_plot:
                        if 'vmin std' in self.in_fields[v][keyplot]:
                            vmin = self.in_fields[v][keyplot]['vmin std']
                        else:
                            vmin = None
                    if 'vmax' in self.in_fields[v][keyplot]:
                        vmax = self.in_fields[v][keyplot]['vmax']
                    else:
                        vmax = None
                    if std_plot:
                        if 'vmax std' in self.in_fields[v][keyplot]:
                            vmax = self.in_fields[v][keyplot]['vmax std']
                        else:
                            vmax = None

                    plot_mesh = 'plot mesh' in self.in_fields[v][keyplot] \
                                and not std_plot
                    if plot_mesh:
                        plot_mesh = self.in_fields[v][keyplot]['plot mesh']
                    if plot_mesh:
                        # Define wet and dry zones mask
                        mask_wet = mask_triangles(self.t2d_mtri, field, relation='geq',
                                                  threshold=0.01)
                        mask_dry = mask_triangles(self.t2d_mtri, field, relation='leq',
                                                  threshold=0.01)
                        # Plotting mesh only on dry zones
                        self.t2d_mtri.set_mask(mask_wet)
                        plot2d_triangle_mesh(ax, self.t2d_mtri, color='k', linewidth=0.01)
                        # Plotting scalar map only on wet zones
                        self.t2d_mtri.set_mask(mask_dry)

                    if v.upper() == 'H':
                        fldname = 'depth'
                        basefile = 'water_level'
                    if v.upper() == 'Z':
                        fldname = 'elevation'
                        basefile = 'water_elevation'
                    if mean_plot:
                        cmap_name = 'winter'
                        basefile = basefile + '_mean'
                        data_name = 'water {} (m) mean of {} members t {}'. \
                            format(fldname, self.ens_size, curr_time)
                    elif std_plot:
                        cmap_name = 'jet'
                        basefile = basefile + '_std'
                        data_name = 'water {} (m) std over {} members t {}'. \
                            format(fldname, self.ens_size, curr_time)
                    else:
                        cmap_name = 'winter'
                        if not self.sgl_run:
                            if self.idx_ori == 0:
                                data_name = 'water {} (m) member {}/{} t {}'. \
                                    format(fldname, self.pidx[self.t2d_inst],
                                           self.ens_size, curr_time)
                            else:
                                data_name = 'water {} (m) member {} t {}'. \
                                    format(fldname, self.pidx[self.t2d_inst] + self.idx_ori,
                                           curr_time)
                        else:
                            data_name = 'water {} (m) t {}'.format(fldname, curr_time)

                    plot2d_scalar_map(fig, ax, self.t2d_mtri, field,
                                      shading='gouraud', cmap_name=cmap_name,
                                      vmin=vmin, vmax=vmax,
                                      data_name=data_name)

                    if mean_plot:
                        filedir = os.path.join(os.path.realpath(self.t2d_resd), v + '_stats_plots',
                                               'mean_{:05d}_{:05d}'.format(self.idx_ori,
                                                                           self.idx_ori + self.ens_size - 1))
                    elif std_plot:
                        filedir = os.path.join(os.path.realpath(self.t2d_resd), v + '_stats_plots',
                                               'std_{:05d}_{:05d}'.format(self.idx_ori,
                                                                          self.idx_ori + self.ens_size - 1))
                    else:
                        filedir = self.t2d_ress
                    if not os.path.exists(filedir):
                        os.makedirs(filedir)

                    filename = os.path.join(filedir, basefile)
                    filename = '{}_{:07d}.{}'.format(filename, int(curr_time), fmt)
                    ax.set_xlabel('X (m)')
                    ax.set_ylabel('Y (m)')
                    fig.savefig(filename, bbox_inches='tight')
                    self.t2d_mtri.set_mask(None)
                    plt.close('all')


    def soft_Barrier(self, max_test=1000000, sleep_microsec=100):
        """
        Provide a soft synchronisation for freeing CPUs while waiting longtime
        """
        req = self.wcomm.Ibarrier()
        done = False
        il_count = 0
        sleep_us = sleep_microsec * 1.e-6
        while not done:
            done = req.Test()
            il_count += 1
            if (il_count >= max_test):
                time.sleep(sleep_us)
