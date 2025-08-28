# coding: utf-8
"""
Tools for the EnKF toolbox: cycling, drawing, file handling
===========================================================
"""
import os
import numpy as np
import datetime as dt
import isodate
import copy
from telapy.tools.da_dapper import EnKF_analysis, GaussRV, UniRV, CovMat, set_seed, mean0, post_process
from scipy.stats import norm
# from AssimDiags.calc_chanvese_lib_phd import calc_discrepancy, heaviside
from AssimDiags.contour import Contour # New library for Chan-Vese computations
try:
    import yaml
    has_yaml = True
except ImportError:
    has_yaml = False

def read_date_(indate):
    """
    Input a date as a datetime object an int list or an isoformat string
    @param indate (datetime or str) input date
    """
    valid_date = False
    if isinstance(indate,list) or isinstance(indate,tuple):
        if len(indate) == 6 and all(isinstance(x, int) for x in indate):
            try:
                outdate = dt.datetime(*indate)
                valid_date = True
            except ValueError:
                valid_date = False
    if isinstance(indate,str):
        try:
            outdate = dt.datetime.fromisoformat(indate)
            valid_date = True
        except ValueError:
            valid_date = False
    if isinstance(indate,dt.datetime):
        outdate = indate
        valid_date = True
    if valid_date:
        return outdate
    else:
        raise ValueError("{} not a valid date format".format(indate))

def read_duration_(inperiod):
    """
    Input a duration in seconds or as an iso duration
    @param inperiod (int or float or str) input duration
    """
    valid_duration = False
    if isinstance(inperiod, int) or isinstance(inperiod, float):
        outperiod = float(inperiod)
        valid_duration = True
    if isinstance(inperiod, str):
        try:
            outperiod = isodate.parse_duration(inperiod).total_seconds()
            valid_duration = True
        except (isodate.isoerror.ISO8601Error, ValueError):
            valid_duration = False
    if valid_duration:
        return outperiod
    else:
        raise ValueError("{} not a valid duration format".format(inperiod))


class AssimWin:
    """
    Define an assimilation window as an object providing useful date and time information
    for assimilation cycling
    """

    def __init__(self, settings_dict):
        """
        Constructor of the class
        @param settings_dirc (dict) dictionary with cycling settings
        """

        # Reformat keys to lowercase single spacing
        sd = {' '.join(k.lower().split()): v for k, v in settings_dict.items()}

        if "time origin" in sd:
            self.time_origin = read_date_(sd["time origin"])
        else:
            raise ValueError("time origin missing in AssimWin settings dictionary")

        if "first date" in sd:
            self.first_date = read_date_(sd["first date"])
        else:
            self.first_date = self.time_origin

        if "assimilation length" in sd:
            self.assim_length = read_duration_(sd["assimilation length"])
        else:
            raise ValueError("assimilation length missing in AssimWin settings dictionary")

        if "previous assimilation length" in sd:
            self.prev_assim_length = read_duration_(sd["previous assimilation length"])
        else:
            self.prev_assim_length = self.assim_length

        if "analysis length" in sd:
            self.analysis_length = min(read_duration_(sd["analysis length"]),self.assim_length)
        else:
            self.analysis_length = self.assim_length

        if "balance length" in sd:
            self.balance_length = read_duration_(sd["balance length"])
        else:
            self.balance_length = 0.0

        if "forecast length" in sd:
            self.forecast_length = read_duration_(sd["forecast length"])
            if self.forecast_length == 0:
                self.forecast_length = None
        else:
            self.forecast_length = None

        self.first_time = (self.first_date - self.time_origin).total_seconds()
        self.bkg_run_length = self.balance_length + self.assim_length
        self.tru_run_length = self.balance_length + self.assim_length
        self.ana_run_length = self.balance_length + self.analysis_length

    def atDate(self, date):
        """
        Update the assimilation window for a given date, rounded to the closest assimilation date
        @param date (list or str or datetime) candidate assimilation date
        """
        indate = read_date_(date)
        cycle = int(round((indate-self.first_date).total_seconds()/self.analysis_length))
        self.atCycle(cycle)

    def atCycle(self, cycle):
        """
        Update the assimilation widow for a given cycle counter
        @param cycle (int) cycle counter
        """
        self.cycle = cycle
        self.ini_cycle = cycle == 0
        self.current_date = self.first_date + dt.timedelta(seconds=cycle*self.analysis_length)
        self.current_time = (self.current_date - self.time_origin).total_seconds()
        self.end_assim_date = self.current_date + dt.timedelta(seconds=self.assim_length)
        self.end_assim_time = (self.end_assim_date - self.time_origin).total_seconds()
        self.end_ana_date = self.current_date + dt.timedelta(seconds=self.analysis_length)
        self.end_ana_time = (self.end_ana_date - self.time_origin).total_seconds()
        if self.forecast_length:
            self.forecast_date = self.end_ana_date
            self.forecast_time = self.end_ana_time
            self.end_fct_date = self.end_ana_date + dt.timedelta(seconds=self.forecast_length)
            self.end_fct_time = (self.end_fct_date - self.time_origin).total_seconds()
        self.restart_date = self.current_date - dt.timedelta(seconds=self.balance_length)
        self.restart_time = (self.restart_date - self.time_origin).total_seconds()
        self.tstamp = self.current_date.isoformat()
        self.gp_kl_tstamp = self.current_date.isoformat()
        if self.balance_length > 0:
            self.tstamp += '-'+isodate.duration_isoformat(dt.timedelta(seconds=self.balance_length))
            self.gp_kl_tstamp += '-'+isodate.duration_isoformat(dt.timedelta(seconds=self.balance_length))
        self.tstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.assim_length))
        if cycle > 0:
            self.prevtstamp = (self.current_date-dt.timedelta(seconds=self.analysis_length)).isoformat()
            if self.balance_length > 0:
                self.prevtstamp += '-'+isodate.duration_isoformat(dt.timedelta(seconds=self.balance_length))
            self.prevtstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.prev_assim_length))
        else:
            self.prevtstamp = None
        if self.forecast_length:
            self.fct_tstamp = self.forecast_date.isoformat()+'+'+isodate.duration_isoformat(dt.timedelta(seconds=self.forecast_length))
            self.gp_kl_tstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.assim_length+self.forecast_length))
        else:
            self.gp_kl_tstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.assim_length))
        self.run_range = (self.restart_date, self.end_assim_date)
        self.run_time_range = (self.restart_time, self.end_assim_time)
        self.balance_time_range = (self.restart_time, self.current_time)
        self.balance_range = (self.restart_date, self.current_date)
        self.balance_time_range = (self.restart_time, self.current_time)
        self.assim_range = (self.current_date, self.end_assim_date)
        self.assim_time_range = (self.current_time, self.end_assim_time)
        self.analysis_range = (self.current_date, self.end_ana_date)
        self.analysis_time_range = (self.current_time, self.end_ana_time)
        self.gp_kl_time_range = self.run_time_range
        if self.forecast_length:
            self.forecast_range = (self.forecast_date, self.end_fct_date)
            self.forecast_time_range = (self.forecast_time, self.end_fct_time)
            self.gp_kl_time_range = (self.restart_time, self.end_fct_time)


class ObsErr:
    """
    Description of the rms on the observations.
    No covariance is taken into account for the moment
    """
    def __init__(self, R_rms):
        """
        The class constructor
        @param R_rms (dict) dictionary of specifications
        """
        if not isinstance(R_rms, dict):
            raise ValueError("Error the ObsErr constructors takes a dict argument")

        R_rms = {' '.join(k.lower().split()): v for k, v in R_rms.items()}
        for v in R_rms:
            for t in R_rms[v]:
                R_rms[v][t] = {' '.join(k.lower().split()): v for k, v in R_rms[v][t].items()}

        self.R_rms = copy.deepcopy(R_rms)

class GaussianAnamorphosis:
    def __init__(self,sample,minval=None,maxval=None,cut_off=None):
        """
        Constructor
        @param sample (numpy array) original sample
        @min (float) physical minimum value of original field
        @max (float) physical maximum value of original field
        @cut_off (float) minimal distance from min or max under which the values are replaced by a normal distribution
        """

        self.minval = minval
        self.maxval = maxval
        self.cut_off = cut_off
        if cut_off is not None and cut_off > 0.:
            self.cut_off = cut_off
            self.cut_min = 1.e-15
            self.minval = minval
            self.maxval = maxval
            cut_values = 0
            if self.minval is not None:
                cut_values = cut_values + (sample < self.minval + self.cut_off).sum()
                min_sample = np.random.uniform(low=self.minval + self.cut_min,
                                               high=self.minval + self.cut_off,
                                               size=(sample < self.minval + self.cut_off).sum())
                sample[sample < self.minval + self.cut_off] = min_sample
            if self.maxval is not None:
                cut_values = cut_values + (sample > self.maxval - self.cut_off).sum()
                max_sample = np.random.uniform(low=self.maxval - self.cut_off,
                                               high=self.maxval - self.cut_min,
                                               size=(sample > self.maxval - self.cut_off).sum())
                sample[sample > self.maxval - self.cut_off] = max_sample
            if cut_values == len(sample):
                raise ValueError("Gaussian Anamorphosis cutting off the whole sample")

        x = np.sort(sample)
        self.N = len(x)
        y = (0.5 + np.arange(self.N)) / float(self.N)
        phys = list(x)
        gauss = list(norm.ppf(y,loc=sample.mean(),scale=sample.std()))
        #gauss = list(norm.ppf(y,loc=np.median(sample),scale=sample.std()))
        # Anamorphosis tails, use reduced slope
        tail_coeff = 0.05
        if self.maxval is not None:
            if phys[-1] != self.maxval and phys[-1] != phys[-2]:
                gauss.append(gauss[-1]+(self.maxval-phys[-1])*
                             tail_coeff*(gauss[-1]-gauss[-2])/(phys[-1]-phys[-2]))
                phys.append(self.maxval)
        if self.minval is not None:
            if phys[0] != self.minval and phys[1] != phys[0]:
                gauss.insert(0,gauss[0]-(phys[0]-self.minval)*
                             tail_coeff*(gauss[1]-gauss[0])/(phys[1]-phys[0]))
                phys.insert(0,self.minval)
        self.gauss = np.array(gauss,dtype=np.float64)
        self.phys = np.array(phys,dtype=np.float64)

    def transform(self,x):
        """
        Apply the anamorphosis
        @param x (numpy array or float) original sample to be transformed
        """
        x=np.asarray(x)
        if x.size == 1 and self.cut_off is not None and self.cut_off > 0.:
            if self.minval is not None:
                x = np.asarray(max(x, self.minval + 0.5*(self.cut_min+self.cut_off)))
            if self.maxval is not None:
                x = np.asarray(min(x, self.maxval - 0.5*(self.cut_min+self.cut_off)))

        if x.size > 1 and self.cut_off is not None and self.cut_off > 0.:
            if self.minval is not None:
                min_sample = np.random.uniform(low=self.minval + self.cut_min,
                                               high=self.minval + self.cut_off,
                                               size=(x < self.minval + self.cut_off).sum())
                x[x < self.minval + self.cut_off] = min_sample
            if self.maxval is not None:
                max_sample = np.random.uniform(low=self.maxval - self.cut_off,
                                               high=self.maxval - self.cut_min,
                                               size=(x > self.maxval - self.cut_off).sum())
                x[x > self.maxval - self.cut_off] = max_sample
        return np.interp(x,self.phys,self.gauss)

    def map_std(self,x,std):
        """
        Map the std around value x to the transformed space
        @param x (float) the origin of the transformation
        @param std (float) the original std
        """
        obserr = GaussRV(C=std**2).sample(2*self.N).flatten()
        obserr = mean0(obserr)
        lt = list(x+obserr)
        ltg = self.transform(lt)
        return ltg.std()

    def map_std_bounded(self,x,std):
        """
        Map the std around value x to the transformed space with a special treatent of
        values closed to the extrema.
        @param x (float) the origin of the transformation
        @param std (float) the original std
        """
        if self.minval is not None and self.maxval is not None:
            if x - self.minval > 2*std and self.maxval - x > 2*std:
                stdg = self.map_std(x,std)
            elif x - self.minval > std and self.maxval - x > std:
                ltup = self.transform(x+std)
                ltdown = self.transform(x-std)
                stdg = ( ltup - ltdown ) / 2.0
            elif x - self.minval <= std:
                ltup = self.transform(x+std)
                lt = self.transform(x)
                stdg = ltup - lt
            elif self.maxval - x <= std:
                lt = self.transform(x)
                ltdown = self.transform(x-std)
                stdg = lt - ltdown
        elif self.maxval is not None:
            if self.maxval - x > 2*std:
                stdg = self.map_std(x,std)
            elif self.maxval - x > std:
                ltup = self.transform(x+std)
                ltdown = self.transform(x-std)
                stdg = ( ltup - ltdown ) / 2.0
            elif self.maxval - x <= std:
                lt = self.transform(x)
                ltdown = self.transform(x-std)
                stdg = lt - ltdown
        elif self.minval is not None:
            if x - self.minval > 2*std:
                stdg = self.map_std(x,std)
            elif x - self.minval > std:
                ltup = self.transform(x+std)
                ltdown = self.transform(x-std)
                stdg = ( ltup - ltdown ) / 2.0
            elif x - self.minval <= std:
                ltup = self.transform(x+std)
                lt = self.transform(x)
                stdg = ltup - lt
        else:
            stdg = self.map_std(x,std)
        return stdg

class ChgVar:
    """
    Description of the change of variables for Hx and y.
    For instance it is used for the gaussian anamorphosis on flood water masks
    """
    def __init__(self, settings):
        """
        The class constructor
        @param settings (dict) dictionary of specifications
        """
        if not isinstance(settings, dict):
            raise ValueError("Error the ChgVar constructors takes a dict argument")

        sd = {' '.join(k.lower().split()): v for k, v in settings.items()}
        for v in sd:
            for t in sd[v]:
                sd[v][t] = {' '.join(k.lower().split()): v for k, v in sd[v][t].items()}

        self.settings = copy.deepcopy(sd)

class EnKF:
    """
    Object that generates the settings for a given type of run on given assimilation window
    or the methods for selecting the observations accordingly to the run type
    """
    def __init__(self,settings_dict={}):
        """
        Constructor of the class
        @param settings_dirc (dict) dictionary with cycling settings
        """

        # Store the user settings
        self.settings_dict = settings_dict

        # Reformat keys to lowercase single spacing
        sd = {' '.join(k.lower().split()): v for k, v in settings_dict.items()}

        if  "ensemble size" in sd:
            self.ens_size = sd["ensemble size"]

        if "results directory" in sd:
            self.top_resdir = sd["results directory"]
        else:
            self.top_resdir = 'enkf_results'

        if "extra mean background" in sd:
            self.extra_mean_background = sd["extra mean background"]
        else:
            self.extra_mean_background = False

        if "ensemble analysis" in sd:
            self.ensemble_analysis = sd["ensemble analysis"]
        else:
            self.ensemble_analysis = True

        if "extra mean analysis" in sd:
            self.extra_mean_analysis = sd["extra mean analysis"]
        else:
            self.extra_mean_analysis = False

        if "initial input dir" in sd:
            self.ini_inpdir = sd["initial input dir"]
        else:
            self.ini_inpdir = None

        if "analysis output frequency" in sd:
            self.out_freq_ana = sd["analysis output frequency"]
        else:
            self.out_freq_ana = None

        if "forecast output frequency" in sd:
            self.out_freq_fct = sd["forecast output frequency"]
        else:
            self.out_freq_fct = self.out_freq_ana

        if "analysis anomalies update method" in sd:
            self.upd_ana = sd["analysis anomalies update method"]
        else:
            self.upd_ana = 'Persist'

        if "analysis anomalies inflation factor" in sd:
            self.infl_ana = sd["analysis anomalies inflation factor"]
        else:
            self.infl_ana = None

        if 'background anomalies from' in sd:
            self.bkg_anomalies_from = sd["background anomalies from"].lower()
            if 'draw' in self.bkg_anomalies_from or 'pert' in self.bkg_anomalies_from or 'rand' in self.bkg_anomalies_from:
                self.bkg_anomalies_from = 'random'
            if 'persist' in self.bkg_anomalies_from:
                self.bkg_anomalies_from = 'persist'
            if 'ana' in self.bkg_anomalies_from:
                self.bkg_anomalies_from = 'analysis'
                if not self.infl_ana or self.infl_ana <= 1.0:
                    print("WARNING: background analysis taken from analysis without inflation")
            if 'file' in self.bkg_anomalies_from or 'precom' in self.bkg_anomalies_from:
                self.bkg_anomalies_from = 'file'
        else:
            self.bkg_anomalies_from = 'random'

        if "fraction of analysis anomalies in background" in sd:
            self.xa_anom_wgt = min(max(sd["fraction of analysis anomalies in background"],0.),1.)
        else:
            self.xa_anom_wgt = 0.0

        if "random seed prescribed" in sd:
            if sd["random seed prescribed"] is None:
                self.random_seed = 'no'
            else:
                sd["random seed prescribed"] = ' '.join(sd["random seed prescribed"].lower().split())
                if sd["random seed prescribed"] == 'no' or sd["random seed prescribed"] == 'never':
                    self.random_seed = 'no'
                if sd["random seed prescribed"] == 'once' or sd["random seed prescribed"] == 'constant':
                    self.random_seed = 'once'
                if 'any' in sd["random seed prescribed"] or 'window' in sd["random seed prescribed"]:
                    self.random_seed = 'any'
        else:
            self.random_seed = 'no'

        if "verbosity" in sd:
            self.verbosity = sd["verbosity"]
        else:
            self.verbosity = 'TERSE'
        self.verbose = self.verbosity == 'VERBOSE' or self.verbosity == 'DEBUG'
        self.debug = self.verbosity == 'DEBUG'

        if "cycling" in sd:
            self.assim_win = AssimWin(sd["cycling"])
            self.seed_set = False

    def window_at_date(self, date):
        """
        Set up the assimilation window for a given date, rounded to the closest assimilation date
        @param date (list or str or datetime) candidate assimilation date
        """
        self.assim_win.atDate(date)
        if not self.seed_set:
            if self.random_seed == 'once':
                set_seed(3000)
            if self.random_seed == 'any':
                set_seed((self.assim_win.cycle+1)*3000)
            self.seed_set = True
        return self.assim_win

    def window_at_cycle(self, cycle):
        """
        Set up the assimilation window for a given cycle counter
        @param cycle (int) cycle counter
        """
        self.assim_win.atCycle(cycle)
        if not self.seed_set:
            if self.random_seed == 'once':
                set_seed(3000)
            if self.random_seed == 'any':
                set_seed((self.assim_win.cycle)+1*3000)
            self.seed_set = True
        return self.assim_win

    def background_run_settings(self,first_member=None):
        """
        Create the run settings dictionary for an ensemble background run
        @param first_member (int) optional counter of the first member in the current run
        """
        assim_win = self.assim_win
        resdir = os.path.join(self.top_resdir,'bkg_'+assim_win.tstamp)
        if assim_win.ini_cycle:
            inpdir = self.ini_inpdir
            single_restart = True
        else:
            inpdir = os.path.join(self.top_resdir,'ana_'+assim_win.prevtstamp)
            single_restart = not self.ensemble_analysis

        settings = {'restart time': assim_win.restart_time,
                    'restart dir': inpdir,
                    'single restart': single_restart,
                    'results dir': resdir,
                    'results prefix': 'member',
                    'run length': assim_win.bkg_run_length,
                    'rst timelist': [assim_win.analysis_length],
                    'rst final': False,
                    'slf timelist': [],
                    'slf final': False}

        if not assim_win.ini_cycle:
            settings['reset initial time'] = False

        if first_member:
            settings['first member'] = first_member

        return settings

    def extra_mean_background_run_settings(self):
        """
        Create the run settings dictionary for a mean analysis run
        @param first_member (int) optional counter of the first member in the current run
        """
        settings = self.background_run_settings(first_member=None)
        settings['single restart'] = True

        return settings

    def analysis_run_settings(self,first_member=None):
        """
        Create the run settings dictionary for an analysis run
        @param first_member (int) optional counter of the first member in the current run
        """
        assim_win = self.assim_win
        resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        if assim_win.ini_cycle:
            inpdir = self.ini_inpdir
            single_restart = True
        else:
            inpdir = os.path.join(self.top_resdir,'ana_'+assim_win.prevtstamp)
            single_restart = not self.ensemble_analysis

        settings = {'restart time': assim_win.restart_time,
                    'restart dir': inpdir,
                    'results dir': resdir,
                    'run length': assim_win.ana_run_length,
                    'slf timelist': [],
                    'rst timelist': [assim_win.analysis_length],
                    'rst final': False}

        if not assim_win.ini_cycle:
            settings['reset initial time'] = False

        if self.out_freq_ana:
            settings['slf freq'] = self.out_freq_ana

        if self.ensemble_analysis:
            settings['single restart'] = single_restart
            settings['results prefix'] =  'member'

        if assim_win.forecast_length:
            settings['rst final'] = True

        if first_member:
            settings['first member'] = first_member

        return settings

    def extra_mean_analysis_run_settings(self):
        """
        Create the run settings dictionary for a mean analysis run
        @param first_member (int) optional counter of the first member in the current run
        """
        settings = self.analysis_run_settings(first_member=None)
        settings['single restart'] = True

        return settings

    def forecast_run_settings(self,first_member=None):
        """
        Create the run settings dictionary for a forecast run
        @param first_member (int) optional counter of the first member in the current run
        """
        assim_win = self.assim_win
        resdir = os.path.join(self.top_resdir,'fct_'+assim_win.fct_tstamp)
        inpdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        single_restart = not self.ensemble_analysis

        settings = {'restart time': assim_win.end_ana_time,
                    'restart dir': inpdir,
                    'results dir': resdir,
                    'run length': assim_win.forecast_length}

        if self.out_freq_fct:
            settings['slf freq'] = self.out_freq_fct

        if self.ensemble_analysis:
            settings['single restart'] = single_restart
            settings['results prefix'] =  'member'

        if first_member:
            settings['first member'] = first_member

        return settings

    def nature_run_settings(self):
        """
        Create the run settings dictionary for a nature run
        """
        assim_win = self.assim_win
        resdir = os.path.join(self.top_resdir,'tru_'+assim_win.tstamp)
        if assim_win.ini_cycle:
            inpdir = self.ini_inpdir
        else:
            inpdir = os.path.join(self.top_resdir,'tru_'+assim_win.prevtstamp)

        settings = {'restart time': assim_win.restart_time,
                    'restart dir': inpdir,
                    'results dir': resdir,
                    'run length': assim_win.tru_run_length,
                    'slf timelist': [],
                    'rst timelist': [assim_win.analysis_length]} #AP is it the final state? Otherwise rst final if fct

        return settings

    def select_obs_in_win(self,in_obs):
        """
        Select observations in assimilation window and flag to validation the
        observations in the balance range
        @params in_obs (EnsObs) ensemble observation dictionary
        """
        assim_win = self.assim_win
        # Select observations in window and deactivate assimilation in the spinup interval
        obs = in_obs.select_daterange(begin = assim_win.balance_range[0],
                                      end = assim_win.balance_range[1],
                                      set_time_origin = assim_win.time_origin)
        for v in obs.vars:
            for t in obs[v]:
                obs[v][t]['flag'] = ['valid'] * len(obs[v][t]['pos'])

        obs.join(in_obs.select_daterange(begin = assim_win.assim_range[0],
                                         end = assim_win.assim_range[1],
                                         set_time_origin = assim_win.time_origin))

        return obs

    def save_analysis_obs(self,in_obs,first_member=0,subens_size=0,ana_mean=False,file_format='geojson'):
        """
        Set the analysis flag on observations in the analysis range
        and export the observation files
        @params in_obs (EnsObs) ensemble observation dictionary
        @param first_member (int) first member of the ensemble current range
        @param subens_size (int) size of the ensemble current range
        @param ana_mean (bool) switch for the extra analysis run with average parameters
        @param file_format (str) format of the output file ('geojson' or 'shp')
        """
        assim_win = self.assim_win
        if subens_size == 0:
            subens_size = self.ens_size
        has_loc = False
        for v in in_obs.vars:
            for t in in_obs.times_list(v):
                has_loc = has_loc or 'loc' in in_obs[v][t]
                if ana_mean:
                    if 'Hx anom' in in_obs[v][t]:
                        del in_obs[v][t]['Hx anom']
                if ana_mean:
                    if 'Hx mean' in in_obs[v][t]:
                        del in_obs[v][t]['Hx mean']
                    if 'Misfit mean' in in_obs[v][t]:
                        del in_obs[v][t]['Misfit mean']
                if t >= assim_win.analysis_time_range[0] and t <= assim_win.analysis_time_range[1]:
                    in_obs[v][t]['flag'] = [i if i != 'assim' else 'analysis' for i in in_obs[v][t]['flag']]
                    in_obs[v][t]['flag'] = [i if i != 'valid' else 'validation' for i in in_obs[v][t]['flag']]
        in_obs['Properties']['Assimilation length'] = isodate.duration_isoformat(dt.timedelta(seconds=assim_win.assim_length))
        in_obs['Properties']['Analysis length'] = isodate.duration_isoformat(dt.timedelta(seconds=assim_win.analysis_length))
        resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        if has_loc:
            out_obs = copy.deepcopy(in_obs)
            out_obs.strip_loc()
        else:
            out_obs = in_obs
        if self.ensemble_analysis:
            if ana_mean:
                out_obs.save(os.path.join(resdir,'ana_mean_obs.pkl'))
                out_obs.export(os.path.join(resdir,'ana_mean_obs.'+file_format))
            else:
                ensstr = '{:05d}_{:05d}'.format(first_member,first_member + subens_size - 1)
                out_obs.save(os.path.join(resdir,'ana_obs_'+ensstr+'.pkl'))
                out_obs.export(os.path.join(resdir,'ana_obs_'+ensstr+'.'+file_format))
        else:
            out_obs.save(os.path.join(resdir,'analysis_obs.pkl'))
            out_obs.export(os.path.join(resdir,'analysis_obs.'+file_format))

        return in_obs

    def save_background_obs(self,in_obs,first_member=0,subens_size=0,bkg_mean=False,file_format='geojson'):
        """
        Set the analysis flag on observations in the analysis range
        and export the observation files
        @params in_obs (EnsObs) ensemble observation dictionary
        @param first_member (int) first member of the ensemble current range
        @param subens_size (int) size of the ensemble current range
        @param bkg_mean (bool) switch for the extra background run with average parameters
        @param file_format (str) format of the output file ('geojson' or 'shp')
        """
        assim_win = self.assim_win
        if subens_size == 0:
            subens_size = self.ens_size
        has_loc = False
        for v in in_obs.vars:
            for t in in_obs.times_list(v):
                has_loc = has_loc or 'loc' in in_obs[v][t]
                if bkg_mean:
                    if 'Hx anom' in in_obs[v][t]:
                        del in_obs[v][t]['Hx anom']
                    if 'Hx mean' in in_obs[v][t]:
                        del in_obs[v][t]['Hx mean']
                    if 'Misfit mean' in in_obs[v][t]:
                        del in_obs[v][t]['Misfit mean']
        if has_loc:
            out_obs = copy.deepcopy(in_obs)
            out_obs.strip_loc()
        else:
            out_obs = in_obs
        resdir = os.path.join(self.top_resdir,'bkg_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(first_member,first_member + subens_size - 1)
        if bkg_mean:
            out_obs.save(os.path.join(resdir,'bkg_mean_obs.pkl'))
            out_obs.export(os.path.join(resdir,'bkg_mean_obs.geojson'))
        else:
            out_obs.save(os.path.join(resdir,'bkg_obs_'+ensstr+'.pkl'))
            out_obs.export(os.path.join(resdir,'bkg_obs_'+ensstr+'.'+file_format))

        return in_obs

    def set_mean_quantities(self,ens_obs,mean_obs):
        """
        Replace the mean quantities and the anomalies by what has been computed in
        an extra background run with mean parameters
        @params ens_obs (EnsObs) ensemble observation dictionary
        @params mean_obs (EnsObs) mean run observation dictionary
        """
        for v in ens_obs.vars:
            for t in ens_obs.times_list(v):
                slot = ens_obs[v][t]
                instrs = [' '.join(k.lower().split()) for k in slot['instr']]
                points = slot['pos']
                chv_id = [i for i in range(len(points)) if 'chan vese' in instrs[i]]
                if len(chv_id) > 0:
                    epsilon = None
                    if 'Chan Vese' in ens_obs['Properties']:
                        if 'epsilon' in ens_obs['Properties']['Chan Vese']:
                            epsilon = ens_obs['Properties']['Chan Vese']['epsilon']

                if 'Hx mean' in slot and 'Hx' in mean_obs[v][t]:
                    slot['Hx mean'] = copy.deepcopy(mean_obs[v][t]['Hx'])
                    
                if 'Misfit mean' in slot and 'Misfit' in mean_obs[v][t]:
                    slot['Misfit mean'] = copy.deepcopy(mean_obs[v][t]['Misfit'])

                if 'Hx mean' in slot:
                    mean_contour = None
                    for i in range(self.ens_size):
                        slot['Hx anom'][i,:] = slot['Hx'][i,:] - slot['Hx mean']
                        
                    if not len(chv_id) > 0:
                        continue
                    print(f"set_mean_quantities for variable {v} at time {t}")
                    ids = [' '.join(k.lower().split()) for k in slot['id']]
                    chv_id_2 = np.unique(ids).tolist()
                    for idx, area in enumerate(chv_id_2):
                        mean_contour = None # reset mean contour for each member
                        bounds = slot['bounds'][idx]
                        nx = slot['nx'][idx]
                        ny = slot['ny'][idx]
                        
                        mask = (np.array(ids) == area) * 1
                        selected_pos = np.array(slot['pos'])[mask == 1]
                        mean_contour, pos_mask, _ = Contour.create_contour_from_grid(
                                bounds,
                                ny,
                                nx,
                                np.array(slot['Hx mean'])[mask == 1], 
                                selected_pos, 
                                return_grid=False,
                                return_mask=True
                                )
                        for nmb in range(self.ens_size):
                            member_lvlset = np.empty((pos_mask.shape[0], pos_mask.shape[1]), dtype=np.float32)
                            member_lvlset.fill(np.nan)
                            member_lvlset[pos_mask == True] = np.array(slot['Hx'])[nmb, mask==1]
                            member_contour = Contour(member_lvlset, threshold=0,  epsilon=epsilon)
                            
                            Hobs = - member_contour.compute_cv_gradient(mean_contour)
                            Yc = Hobs.flatten() * (member_contour.get_contour().flatten() - mean_contour.get_contour().flatten()) 
                            
                            slot['Hx anom'][nmb, mask == 1] = Yc[(pos_mask == True).flatten()]
                            
        #AP remove the three following lines
        resdir = os.path.join(self.top_resdir,'bkg_'+self.assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(0,self.ens_size-1)
        ens_obs.save(os.path.join(resdir,'bkg_obs_upd_'+ensstr+'.pkl'))
        
        return ens_obs

    def set_obs_err(self,ens_obs,obs_err):
        """
        Update the obs rms if prescribed and discard observations if required
        @params ens_obs (EnsObs) ensemble observation dictionary
        @params obs_err (ObsErr) observation error parameters
        """
        ens_obs.ops_to_timecode()
        for v in ens_obs.vars:
            for t in ens_obs.times_list(v):
                if 'std' not in ens_obs[v][t]:
                    ens_obs[v][t]['std'] = np.full(len(ens_obs[v][t]['pos']),0.,dtype=np.float64)
                for i, (flag,instr) in enumerate(zip(ens_obs[v][t]['flag'],ens_obs[v][t]['instr'])):
                    if flag == 'assim':
                        instr = ' '.join(instr.lower().split())
                        if instr in obs_err.R_rms:
                            if 'kind' not in obs_err.R_rms[instr][v]:
                                obs_err.R_rms[instr][v]['kind'] = 'from obs file'
                            if obs_err.R_rms[instr][v]['kind'].lower() == 'proportional':
                                if 'fixed min' not in obs_err.R_rms[instr][v]:
                                    obs_err.R_rms[instr][v]['fixed min'] = 0.0
                                if obs_err.R_rms[instr][v]['fixed min'] is None:
                                    obs_err.R_rms[instr][v]['fixed min'] = 0.0
                                ens_obs[v][t]['std'][i] = max(obs_err.R_rms[instr][v]['coeff']*
                                                              abs(ens_obs[v][t]['val'][i]),
                                                              obs_err.R_rms[instr][v]['fixed min'])
                            elif obs_err.R_rms[instr][v]['kind'].lower() == 'inflate std':
                                if not obs_err.R_rms[instr][v]['coeff']:
                                    obs_err.R_rms[instr][v]['coeff'] = 1.0
                                ens_obs[v][t]['std'][i] *= obs_err.R_rms[instr][v]['coeff']
                            elif obs_err.R_rms[instr][v]['kind'].lower() == 'misfit fraction':
                                if 'fixed min' not in obs_err.R_rms[instr][v]:
                                    obs_err.R_rms[instr][v]['fixed min'] = 0.00000001
                                if 'Misfit mean' in ens_obs[v][t]:
                                    msf = abs(ens_obs[v][t]['Misfit mean'][i])
                                else:
                                    msf = abs(ens_obs[v][t]['Misfit'][i])
                                ens_obs[v][t]['std'][i] = max(obs_err.R_rms[instr][v]['coeff'] * msf,
                                                              obs_err.R_rms[instr][v]['fixed min'])
                            elif obs_err.R_rms[instr][v]['kind'].lower() == 'fixed':
                                ens_obs[v][t]['std'][i] = obs_err.R_rms[instr][v]['fixed val']
                                
                            if 'increase on subwindows up to' in obs_err.R_rms[instr][v]:
                                if obs_err.R_rms[instr][v]['increase on subwindows up to']:
                                    subwin = int((t - self.assim_win.assim_time_range[0])/self.assim_win.analysis_length)
                                    nsubwins = int(self.assim_win.assim_length/self.assim_win.analysis_length)
                                    if nsubwins > 1:
                                        coeffmax = obs_err.R_rms[instr][v]['increase on subwindows up to']
                                        coeff = 1 + (coeffmax-1)*subwin/(nsubwins-1)
                                        ens_obs[v][t]['std'][i] = coeff * ens_obs[v][t]['std'][i]
                            if 'misfit threshold' in obs_err.R_rms[instr][v]:
                                thr = obs_err.R_rms[instr][v]['misfit threshold']
                                if thr is not None:
                                    if not isinstance(thr, dict):
                                        thr_kind = 'proportional'
                                        thr = {'coeff':thr}
                                    else:
                                        thr_kind = thr['kind'].lower()
                                    if thr_kind == 'proportional':
                                        thr_coeff = thr['coeff']
                                    elif thr_kind == 'fixed':
                                        thr_coeff = thr['fixed val']
                                    if thr_coeff != 0.0:
                                        if 'Misfit mean' in ens_obs[v][t]:
                                            msf = abs(ens_obs[v][t]['Misfit mean'][i])
                                        else:
                                            msf = abs(ens_obs[v][t]['Misfit'][i])
                                        if thr_kind == 'proportional':
                                            condition = msf > thr_coeff*ens_obs[v][t]['std'][i]
                                        elif thr_kind == 'fixed':
                                            condition = msf > thr_coeff
                                        if condition:
                                            if 'id' in ens_obs[v][t]:
                                                obsid = ens_obs[v][t]['id'][i]
                                            else:
                                                obsid = 'of var {} nr {}'.format(v, i)
                                            print('Obs selection: discarding obs {} at time {} Misfit {} rms {}'.format(obsid,
                                                  t,msf,ens_obs[v][t]['std'][i]))
                                            ens_obs[v][t]['flag'][i] = 'discard'
                        # Check that water depth observations can be represented by the model
                        # i.e. they are nonnegative once accounted for bias and uncertainty
                        if v.lower() == 'h':
                            minh = 0
                            if 'mod bias' in ens_obs[v][t]:
                                minh = ens_obs[v][t]['mod bias'][i]
                            if ens_obs[v][t]['val'][i] < minh + 2*ens_obs[v][t]['std'][i]:
                                if 'id' in ens_obs[v][t]:
                                    obsid = ens_obs[v][t]['id'][i]
                                else:
                                    obsid = 'of var {} nr {}'.format(v, i)
                                print('Obs selection: discarding obs {} at time {} Val {} rms {} min {}'.format(obsid,
                                       t,ens_obs[v][t]['val'][i],ens_obs[v][t]['std'][i], minh))
                                ens_obs[v][t]['flag'][i] = 'discard'
        return ens_obs

    def set_obs_pert(self,ens_obs,obs_pert):
        """
        Update the rms of obs perturbation for stochastic EnKF
        @params ens_obs  (EnsObs) ensemble observation dictionary
        @params obs_pert (ObsErr) observation error parameters
        """
        ens_obs.ops_to_timecode()
        for v in ens_obs.vars:
            for t in ens_obs.times_list(v):
                if 'pert' not in ens_obs[v][t]:
                    ens_obs[v][t]['pert'] = copy.deepcopy(ens_obs[v][t]['std'])
                for i, (flag,instr) in enumerate(zip(ens_obs[v][t]['flag'],ens_obs[v][t]['instr'])):
                    if flag == 'assim':
                        instr = ' '.join(instr.lower().split())
                        if instr in obs_pert.R_rms:
                            if 'kind' not in obs_pert.R_rms[instr][v]:
                                obs_pert.R_rms[instr][v]['kind'] = 'from obs file'
                            if obs_pert.R_rms[instr][v]['kind'].lower() == 'proportional':
                                if not obs_pert.R_rms[instr][v]['fixed min']:
                                    obs_pert.R_rms[instr][v]['fixed min'] = 0.0
                                ens_obs[v][t]['pert'][i] = max(obs_pert.R_rms[instr][v]['coeff']*
                                                              abs(ens_obs[v][t]['val'][i]),
                                                              obs_pert.R_rms[instr][v]['fixed min'])
                            elif obs_pert.R_rms[instr][v]['kind'].lower() == 'inflate std':
                                if not obs_pert.R_rms[instr][v]['coeff']:
                                    obs_pert.R_rms[instr][v]['coeff'] = 1.0
                                ens_obs[v][t]['pert'][i] = ens_obs[v][t]['std'][i]*obs_pert.R_rms[instr][v]['coeff']
                            elif obs_pert.R_rms[instr][v]['kind'].lower() == 'fixed':
                                ens_obs[v][t]['pert'][i] = obs_pert.R_rms[instr][v]['fixed val']
        return ens_obs

    def assign_osse_obs(self,true_obs,osse_noise=None,file_format='geojson'):
        """
        Create a perturbed EnsObs from a nature run output to be used for OSSE
        @param true_obs (EnsObs) the output of a nature run
        @param osse_noise (float) fraction of obs value used as sigma of a Gaussian perturbation
        @param file_format (str) format of the output file (None, 'geojson' or 'shp')
        """
        if osse_noise and osse_noise != 0.0:
            ynoise = GaussRV(C=(np.abs(true_obs.flatten('Hx'))*osse_noise)**2)
            ypert = mean0(ynoise.sample(N=1),axis=1,rescale=False).squeeze()
        else:
            ypert = np.zeros(true_obs.full_size)
        pos = 0
        for v in true_obs.vars:
            for t in true_obs.times_list(v):
                if self.verbose:
                    print('True obs values for {} at {}\n'.format(v,t),true_obs[v][t]['Hx'])
                true_obs[v][t]['val'] = copy.deepcopy(true_obs[v][t]['Hx'])
                true_obs[v][t]['tru'] = copy.deepcopy(true_obs[v][t]['Hx'])
                del true_obs[v][t]['Hx']
                if 'Misfit' in true_obs[v][t]: del true_obs[v][t]['Misfit']
                obspert = ypert[pos:pos+true_obs[v][t]['val'].size]
                if 'flag' in true_obs[v][t]:
                    mask = np.where(np.array(true_obs[v][t]['flag'])!='valid')
                    true_obs[v][t]['val'][mask] += obspert[mask]
                else:
                    true_obs[v][t]['val'] += obspert
                pos += true_obs[v][t]['val'].size
        true_obs.save(os.path.join(self.nature_run_settings()['results dir'],'synthetic_obs.pkl'))
        if file_format:
            true_obs.export(os.path.join(self.nature_run_settings()['results dir'],'synthetic_obs.'+file_format))
        return true_obs

    def change_var(self,ens_obs,chg_var):
        """
        Change the Hx, val, std and pert variables accordingly to the input specifications.
        Create a copy of the unmodified values for the reset_var operation.
        @params ens_obs (EnsObs) ensemble observation dictionary
        @params chg_var (ChgVar) change of variable specifications
        """
        ens_obs.ops_to_timecode()
        for v in ens_obs.vars:
            for t in ens_obs.times_list(v):
                for i, (flag,instr) in enumerate(zip(ens_obs[v][t]['flag'],ens_obs[v][t]['instr'])):
                    if flag == 'assim':
                        instr = ' '.join(instr.lower().split())
                        if instr in chg_var.settings:
                            Hxg = ens_obs[v][t]['Hx'][:,i]
                            valg = ens_obs[v][t]['val'][i]
                            if 'val ori' not in ens_obs[v][t]:
                                ens_obs[v][t]['val ori'] = np.full(len(ens_obs[v][t]['pos']),np.nan,dtype=np.float64)
                            ens_obs[v][t]['val ori'][i] = copy.deepcopy(ens_obs[v][t]['val'][i])
                            stdg = ens_obs[v][t]['std'][i]
                            if 'std ori' not in ens_obs[v][t]:
                                ens_obs[v][t]['std ori'] = np.full(len(ens_obs[v][t]['pos']),np.nan,dtype=np.float64)
                            ens_obs[v][t]['std ori'][i] = copy.deepcopy(ens_obs[v][t]['std'][i])
                            if 'pert' in ens_obs[v][t]:
                                pertg = ens_obs[v][t]['pert'][i]
                                if 'pert ori' not in ens_obs[v][t]:
                                    ens_obs[v][t]['pert ori'] = np.full(len(ens_obs[v][t]['pos']),np.nan,dtype=np.float64)
                                ens_obs[v][t]['pert ori'][i] = copy.deepcopy(ens_obs[v][t]['pert'][i])
                            if chg_var.settings[instr][v]['kind'].lower() == 'gaussiananamorphosis':
                                minval = None
                                maxval = None
                                cut_off = None
                                map_std_method = None
                                if 'min val' in chg_var.settings[instr][v]:
                                    minval = chg_var.settings[instr][v]['min val']
                                if 'max val' in chg_var.settings[instr][v]:
                                    maxval = chg_var.settings[instr][v]['max val']
                                if 'cut off' in chg_var.settings[instr][v]:
                                    cut_off = chg_var.settings[instr][v]['cut off']
                                if 'map std method' in chg_var.settings[instr][v]:
                                    map_std_method = chg_var.settings[instr][v]['map std method']
                                g_ana = GaussianAnamorphosis(ens_obs[v][t]['Hx'][:,i],
                                                             minval,maxval,cut_off)
                                Hxg = g_ana.transform(ens_obs[v][t]['Hx'][:,i])
                                valg = g_ana.transform(ens_obs[v][t]['val'][i])
                                if map_std_method is None or \
                                   map_std_method.lower() in ['no', 'none', 'original', 'default']:
                                    stdg = ens_obs[v][t]['std'][i]
                                    if 'pert' in ens_obs[v][t]:
                                        if ens_obs[v][t]['pert'][i] != 0.:
                                            pertg = ens_obs[v][t]['pert'][i]
                                elif map_std_method.lower() in ['bounded']:
                                    stdg = g_ana.map_std_bounded(ens_obs[v][t]['val'][i],
                                                                 ens_obs[v][t]['std'][i])
                                    if 'pert' in ens_obs[v][t]:
                                        if ens_obs[v][t]['pert'][i] != 0.:
                                            pertg = g_ana.map_std_bounded(ens_obs[v][t]['val'][i],
                                                                          ens_obs[v][t]['pert'][i])
                                elif map_std_method.lower() in ['randomized','random','draw']:
                                    stdg = g_ana.map_std(ens_obs[v][t]['val'][i],
                                                         ens_obs[v][t]['std'][i])
                                    if 'pert' in ens_obs[v][t]:
                                        if ens_obs[v][t]['pert'][i] != 0.:
                                            pertg = g_ana.map_std(ens_obs[v][t]['val'][i],
                                                                  ens_obs[v][t]['pert'][i])
                                del g_ana

                            ens_obs[v][t]['Hx'][:,i] = copy.deepcopy(Hxg)
                            ens_obs[v][t]['val'][i] = copy.deepcopy(valg)
                            ens_obs[v][t]['std'][i] = copy.deepcopy(stdg)
        return ens_obs

    def reset_var(self,ens_obs):
        """
        Reset the val, std and pert variables as before a change of var.
        @params ens_obs (EnsObs) ensemble observation dictionary
        """
        ens_obs.ops_to_timecode()
        for v in ens_obs.vars:
            for t in ens_obs.times_list(v):
                if 'val ori' in ens_obs[v][t]:
                    for i, (flag,instr) in enumerate(zip(ens_obs[v][t]['flag'],ens_obs[v][t]['instr'])):
                        if flag == 'assim':
                            if not np.isnan(ens_obs[v][t]['val ori'][i]):
                                ens_obs[v][t]['val'][i] = copy.deepcopy(ens_obs[v][t]['val ori'][i])
                            if not np.isnan(ens_obs[v][t]['std ori'][i]):
                                ens_obs[v][t]['std'][i] = copy.deepcopy(ens_obs[v][t]['std ori'][i])
                            if 'pert' in ens_obs[v][t]:
                                if not np.isnan(ens_obs[v][t]['pert ori'][i]):
                                    ens_obs[v][t]['pert'][i] = copy.deepcopy(ens_obs[v][t]['pert ori'][i])
                    del ens_obs[v][t]['val ori']
                    del ens_obs[v][t]['std ori']
                    if 'pert ori' in ens_obs[v][t]:
                        del ens_obs[v][t]['pert ori']
        return ens_obs

    def perturbed_control(self,ctrl,mean_background=False,first_member=0,subens_size=0):
        """
        Provides the perturbed control for the current window
        @param ctrl (Control) the description of the control and its perturbations
        @param first_member (int) optional counter of the first member in the current run
        @param subens_size (int) size of the ensemble current range
        """
        assim_win = self.assim_win
        if subens_size == 0:
            subens_size = self.ens_size

        bkg_anomalies_from = copy.deepcopy(self.bkg_anomalies_from)

        # Assign the analysis  mean to the control mean but on the very first cycle
        if assim_win.ini_cycle:
            xb = ctrl.xb
        else:
            inpdir = os.path.join(self.top_resdir,'ana_'+assim_win.prevtstamp)
            ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
            xb = np.load(os.path.join(inpdir,'ana_mean_xa_'+ensstr+'.npy'))
            if ctrl.has_reset_bkg:
                xb = np.where(ctrl.reset_bkg, ctrl.xb, xb)

        if mean_background:
            ens_pert = xb
            test_pert = ens_pert
        else:
            if bkg_anomalies_from == 'file':
                if os.path.isfile(ctrl.in_pert_file):
                    ens_pert = np.load(ctrl.in_pert_file)[first_member:first_member+subens_size,:]
                else:
                    bkg_anomalies_from = 'random'

            if bkg_anomalies_from == 'analysis':
                if assim_win.ini_cycle:
                    bkg_anomalies_from = 'random'
                else:
                    ens_pert = np.load(os.path.join(inpdir,'ana_anomalies_'+ensstr+'.npy'))
                    ens_pert = ens_pert[first_member:first_member+subens_size,:]

            if bkg_anomalies_from == 'persist':
                if assim_win.ini_cycle:
                    bkg_anomalies_from = 'random'
                else:
                    ens_pert = np.load(os.path.join(inpdir,'bkg_anomalies_'+ensstr+'.npy'))
                    ens_pert = ens_pert[first_member:first_member+subens_size,:]

            if bkg_anomalies_from == 'random':
                if assim_win.ini_cycle:
                    xa_anom_wgt = 0.
                    xa_anom = np.zeros(len(ctrl.xb),dtype=np.float64)
                else:
                    xa_anom_wgt = self.xa_anom_wgt
                    xa_anom = np.load(os.path.join(inpdir,'ana_anomalies_'+ensstr+'.npy')).std(axis=0,ddof=1)

                # Create the perturbation set for the ensemble run
                mask_uni = np.where(ctrl.pert_law=='Uniform')[0]
                nb_uni = len(mask_uni)
                mask_norm = np.where(ctrl.pert_law=='Normal')[0]
                nb_norm = len(mask_norm)
                ens_pert = np.zeros((self.ens_size,nb_uni+nb_norm))
                if nb_uni > 0:
                    uni_sigma = (1.-xa_anom_wgt) * ctrl.pert_sigma[mask_uni] + \
                                xa_anom_wgt * xa_anom[mask_uni]
                    ens_pert[:,mask_uni] = UniRV(C=uni_sigma**2).sample(self.ens_size)
                if nb_norm > 0:
                    norm_sigma = (1.-xa_anom_wgt) * ctrl.pert_sigma[mask_norm] + \
                                 xa_anom_wgt * xa_anom[mask_norm]
                    ens_pert[:,mask_norm] = GaussRV(C=norm_sigma**2).sample(self.ens_size)
                # Recenter anomalies around 0 and account for N/(N-1) var. reduction
                ens_pert = mean0(ens_pert)

            # Store the anomalies in the bkg result directory
            resdir = os.path.join(self.top_resdir,'bkg_'+assim_win.tstamp)
            if not os.path.exists(resdir):
                os.makedirs(resdir)
            outfile = os.path.join(resdir,'ensemble_anomalies_{}_members.npy'.format(self.ens_size))
            np.save(outfile, ens_pert)

            # Add 0 centered anomalies to background state
            ens_pert = xb + ens_pert
            if hasattr(ctrl.pert_config, "enforce_range"):
                ens_pert = ctrl.pert_config.enforce_range(ens_pert)

            test_pert = ens_pert[0]

        if self.debug:
            print ('ens_pert=', ens_pert)
        # Validate the pertubation
        if not ctrl.pert_mapper(None, test_pert, validate=True):
            raise Exception("Perturbation sample {}\n".format(test_pert),
                            "does not comply with mapper config",
                            ctrl.pert_mapper(None, None, descr=True),
                            " STOP")
        return ens_pert

    def analysis_control(self,ctrl,mean_analysis=False,first_member=None,subens_size=None):
        """
        Provides the control as computed from the assimilation for the current window
        @param ctrl (Control) the description of the control and its perturbations
        @param mean_analysis (bool) run a single analysis with mean parameters
        @param first_member (int) optional counter of the first member in the current run
        @param subens_size (int) size of the ensemble current range
        """
        assim_win = self.assim_win
        if subens_size == 0:
            subens_size = self.ens_size
        inpdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
        xa_mean = np.load(os.path.join(inpdir,'ana_mean_xa_'+ensstr+'.npy'))

        mean_analysis = mean_analysis or (not self.ensemble_analysis)

        if mean_analysis:
            ens_pert = xa_mean
        else:
            xa_anom = np.load(os.path.join(inpdir,'ana_anomalies_'+ensstr+'.npy'))
            if first_member is not None and subens_size is not None:
                xa_anom = xa_anom[first_member:first_member+subens_size,:]
            # Add 0 centered anomalies to background state
            ens_pert = xa_mean + xa_anom

        if hasattr(ctrl.pert_config, "enforce_range"):
            ens_pert = ctrl.pert_config.enforce_range(ens_pert)
        if not mean_analysis and ctrl.has_mean_analysis:
            for i in range(ens_pert.shape[0]):
                ens_pert[i,:] = np.where(ctrl.mean_analysis,xa_mean,ens_pert[i,:])
        if self.debug:
            print ('ens_pert=', ens_pert)
        if mean_analysis:
            test_pert = ens_pert
        else:
            test_pert = ens_pert[0]
        # Validate the pertubation
        if not ctrl.pert_mapper(None, test_pert, validate=True):
            raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                            "does not comply with mapper config",
                            ctrl.pert_mapper(None, None, descr=True),
                            " STOP")
        return ens_pert

    def enkf_analysis(self,ens_obs,ctrl=None,hbht_loc=None,bht_loc=None):
        """
        EnKF update of the control
        @param ens_obs (EnsObs) the result of an ensemble background run
        @param ctrl (Control) the description of the control and its perturbations
        @param hbht_loc (np.array) localisation in observation space
        @param bht_loc (np.array) localisation between obs representers and control
        """
        assim_win = self.assim_win
        print('Assimilation starts at {}'.format(assim_win.tstamp))
        ens_obs.ops_to_timecode()
        Ne = len(ens_obs.members)
        print('Ensemble size is {}'.format(Ne))
        Nobs = ens_obs.get_flagged_size(flag='assim')
        print('Total obs vector size is {}'.format(Nobs))

        resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
        if not os.path.exists(resdir):
            os.makedirs(resdir)
        if Nobs == 0:
            print('No valid observations on current window: xa will be a copy of xb')
            xb = ens_obs['Properties']['Pert']
            xa = copy.deepcopy(xb)
            xa_anom = xa-xa.mean(0)
        else:
            print('x_b anomalies from {}'.format(self.bkg_anomalies_from))
            if self.bkg_anomalies_from == 'random':
                print('fraction of x_a in x_b anomalies {}'.format(self.xa_anom_wgt))
            print('x_a update method {}'.format(self.upd_ana))
            if self.infl_ana:
                print('x_a inflation factor {}'.format(self.infl_ana))

            xb = ens_obs['Properties']['Pert']
            Hx_anom = ens_obs.flatten('Hx anom',flag='assim')
            dY = ens_obs.flatten('Misfit',flag='assim')
            dy = ens_obs.flatten('Misfit mean',flag='assim')
            y_rms = ens_obs.flatten('std',flag='assim')
            y_pert = ens_obs.flatten('pert',flag='assim')
            if y_pert is None:
                y_pert = y_rms

            if self.verbose:
                printopt = np.get_printoptions()
                np.set_printoptions(threshold=np.inf)
                print('flattened Hx_anom\n',Hx_anom)
                print('flattened dY\n',dY)
                print('flattened dy\n',dy)
                np.set_printoptions(**printopt)

            obserr = GaussRV(C=y_rms**2,kind='diag_only')
            if self.verbose:
                printopt = np.get_printoptions()
                np.set_printoptions(threshold=np.inf)
                print ('flattened Obs std\n',y_rms)
                np.set_printoptions(**printopt)
                print ('R matrix\n', obserr.C)

            obspert = GaussRV(C=y_pert**2,kind='diag_only')
            if self.verbose:
                print ('Obs pert matrix\n', obspert.C)

            if self.verbose:
                printopt = np.get_printoptions()
                np.set_printoptions(threshold=np.inf)
                if hbht_loc is not None:
                    print('HBH^T localisation\n',hbht_loc)
                if bht_loc is not None:
                    print('BH^T localisation\n',bht_loc)
                np.set_printoptions(**printopt)

            if self.random_seed == 'once':
                set_seed(3000)
            if self.random_seed == 'any':
                set_seed((self.assim_win.cycle+1)*3000)
             
            xa = EnKF_analysis(xb, Hx_anom, obserr, obspert, dY, dy, self.upd_ana, hbht_loc, bht_loc, resdir=resdir)
            
            del Hx_anom
            del dY
            del dy

            if self.infl_ana:
                xa = post_process(xa, self.infl_ana, rot=None)

            xa_anom = xa-xa.mean(0)

            if ctrl:
                if hasattr(ctrl.pert_config, "enforce_range"):
                    xa = ctrl.pert_config.enforce_range(xa)

        if self.verbose:
            print('\nx_b\n',xb)
            print('x_a\n',xa)

        print('\nx_b mean\n',xb.mean(axis=0))
        print('x_a mean\n',xa.mean(axis=0))
        print('\nx_b std\n',xb.std(axis=0,ddof=1))
        print('x_a std\n',xa.std(axis=0,ddof=1))
        print('')

        # resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        # ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
        # if not os.path.exists(resdir):
        #     os.makedirs(resdir)
        np.save(os.path.join(resdir,'bkg_mean_xb_'+ensstr+'.npy'),xb.mean(0))
        np.save(os.path.join(resdir,'bkg_anomalies_'+ensstr+'.npy'),xb-xb.mean(0))
        np.save(os.path.join(resdir,'ana_mean_xa_'+ensstr+'.npy'),xa.mean(0))
        np.save(os.path.join(resdir,'ana_anomalies_'+ensstr+'.npy'),xa_anom)
        with open(os.path.join(resdir,'ana_summary_'+ensstr+'.txt'), 'w') as fi:
            print('Assimilation starts at {}'.format(assim_win.tstamp), file=fi)
            print('Ensemble size is {}'.format(Ne), file=fi)
            print('Total obs vector size is {}'.format(Nobs), file=fi)
            print('x_b anomalies from {}'.format(self.bkg_anomalies_from), file=fi)
            if self.bkg_anomalies_from == 'random':
                print('fraction of x_a in x_b anomalies {}'.format(self.xa_anom_wgt), file=fi)
            print('x_a update method {}'.format(self.upd_ana), file=fi)
            if self.infl_ana:
                print('x_a inflation factor {}'.format(self.infl_ana), file=fi)
            print('\nx_b mean\n',xb.mean(axis=0), file=fi)
            print('x_a mean\n',xa.mean(axis=0), file=fi)
            print('\nx_b std\n',xb.std(axis=0,ddof=1), file=fi)
            print('x_a std\n',xa.std(axis=0,ddof=1), file=fi)
            if has_yaml:
                print('\nUser settings for EnKF:\n', file=fi)
                print(yaml.dump(self.settings_dict, sort_keys=False, default_flow_style=False), file=fi)
                if ctrl:
                    if hasattr(ctrl, "settings_dict"):
                        print('User settings for Control:\n', file=fi)
                        print(yaml.dump(ctrl.settings_dict, sort_keys=False, default_flow_style=False), file=fi)

        return xa

    def local_enkf_analysis(self,ens_obs,ctrl=None,hbht_loc=None,bht_loc=None,local_win=None):
        """
        EnKF update of the control
        @param ens_obs (EnsObs) the result of an ensemble background run
        @param ctrl (Control) the description of the control and its perturbations
        @param hbht_loc (np.array) localisation in observation space
        @param bht_loc (np.array) localisation between obs representers and control
        @param local_win (np.array) localisation window to subdivise enkf analysis into local ones
        """
        assim_win = self.assim_win
        print('Assimilation starts at {}'.format(assim_win.tstamp))
        ens_obs.ops_to_timecode()
        Ne = len(ens_obs.members)
        print('Ensemble size is {}'.format(Ne))
        Nobs = ens_obs.get_flagged_size(flag='assim')
        print('Total obs vector size is {}'.format(Nobs))

        resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
        if not os.path.exists(resdir):
            os.makedirs(resdir)
        if Nobs == 0:
            print('No valid observations on current window: xa will be a copy of xb')
            xb = ens_obs['Properties']['Pert']
            xa = copy.deepcopy(xb)
            xa_anom = xa-xa.mean(0)
        else:
            print('x_b anomalies from {}'.format(self.bkg_anomalies_from))
            if self.bkg_anomalies_from == 'random':
                print('fraction of x_a in x_b anomalies {}'.format(self.xa_anom_wgt))
            print('x_a update method {}'.format(self.upd_ana))
            if self.infl_ana:
                print('x_a inflation factor {}'.format(self.infl_ana))

            xb = ens_obs['Properties']['Pert']
            
            ids = [' '.join(k.lower().split())
                            for k in ens_obs.flatten('id',flag='assim')]
            y_instrs     = [' '.join(k.lower().split())
                            for k in ens_obs.flatten('instr',flag='assim')]
            
            Hx_anom = ens_obs.flatten('Hx anom',flag='assim')
            dY = ens_obs.flatten('Misfit',flag='assim')
            dy = ens_obs.flatten('Misfit mean',flag='assim')
            y_rms = ens_obs.flatten('std',flag='assim')
            y_pert = ens_obs.flatten('pert',flag='assim')
            
            uniq_instrs = np.unique(y_instrs)
            Not_in_areas = [ii for ii, i in enumerate(uniq_instrs) if 'chan vese' not in i]
            only_dH = True
            if len(Not_in_areas) > 0:
                print('Warning: the following instruments are not in the local areas:',
                        np.array(uniq_instrs)[np.array(Not_in_areas)])
                only_dH = False # areas id should be after in-situ ids
            # From here we run the local EnKF analysis
            xa = np.zeros_like(xb)
            for ncol in range(local_win.shape[1]):
                localized_ctrl = local_win[:,ncol] # should be of size xb / xa
                if localized_ctrl.sum() == 0:
                    continue
                print(f"Running local ETKF analysis on dh_zone_id{ncol+1}")
                xb_local = xb[:, localized_ctrl.astype(bool)]
                # compute localized ids
                ids_index = np.where(localized_ctrl)[0]
                if only_dH:
                    loc_id = [ii for ii, i in enumerate(ids) if i.endswith(f'dh_zone_id{ncol+1}')]
                else: # there are in-situ ids
                    if ncol == 0:
                        loc_id = [ii for ii, i in enumerate(ids) if 'dh_zone_id' not in i]
                    else:
                        loc_id = [ii for ii, i in enumerate(ids) if i.endswith(f'dh_zone_id{ncol}')]
                
                loc_Hx_anom = Hx_anom[:, loc_id]
                loc_dY = dY[:, loc_id]
                loc_dy = dy[loc_id]
                loc_y_rms = y_rms[loc_id]
                loc_y_pert = y_pert[loc_id]
                if loc_y_pert is None:
                    loc_y_pert = loc_y_rms
                if self.verbose:
                    printopt = np.get_printoptions()
                    np.set_printoptions(threshold=np.inf)
                    print('localized Hx_anom\n',loc_Hx_anom)
                    print('localized dY\n',loc_dY)
                    print('localized dy\n',loc_dy)
                    np.set_printoptions(**printopt)
                loc_obserr = GaussRV(C=loc_y_rms**2,kind='diag_only')
                if self.verbose:
                    printopt = np.get_printoptions()
                    np.set_printoptions(threshold=np.inf)
                    print ('localized Obs std\n',loc_y_rms)
                    np.set_printoptions(**printopt)
                    print ('localized R matrix\n', loc_obserr.C)
                    
                loc_obspert = GaussRV(C=loc_y_pert**2,kind='diag_only')
                if self.verbose:
                    print ('localized Obs pert matrix\n', loc_obspert.C)
                    printopt = np.get_printoptions()
                    np.set_printoptions(threshold=np.inf)
                    if hbht_loc is not None:
                        print('HBH^T localisation\n',hbht_loc)
                    if bht_loc is not None:
                        print('BH^T localisation\n',bht_loc)
                    np.set_printoptions(**printopt)
                if self.random_seed == 'once':
                    set_seed(3000)
                if self.random_seed == 'any':
                    set_seed((self.assim_win.cycle+1)*3000)
                
                xa_local = EnKF_analysis(
                    xb_local, loc_Hx_anom, loc_obserr, loc_obspert, loc_dY, loc_dy,
                    self.upd_ana, hbht_loc, bht_loc, resdir=resdir
                    )
                xa[:, localized_ctrl.astype(bool)] += xa_local
            
            # Compute mean for xa if multiple analyses were run on the same localization
            div_sum = local_win.sum(axis=1)
            div_sum[div_sum == 0] = 1.0  # avoid division by zero
            xa = xa / div_sum
            xa[xa == 0] = xb[xa == 0]
                
            del xb_local, loc_dY, loc_dy, loc_Hx_anom, loc_y_rms, loc_y_pert
            del Hx_anom
            del dY
            del dy
            if self.infl_ana:
                xa = post_process(xa, self.infl_ana, rot=None)

            xa_anom = xa-xa.mean(0)

            if ctrl:
                if hasattr(ctrl.pert_config, "enforce_range"):
                    xa = ctrl.pert_config.enforce_range(xa)

        if self.verbose:
            print('\nx_b\n',xb)
            print('x_a\n',xa)

        print('\nx_b mean\n',xb.mean(axis=0))
        print('x_a mean\n',xa.mean(axis=0))
        print('\nx_b std\n',xb.std(axis=0,ddof=1))
        print('x_a std\n',xa.std(axis=0,ddof=1))
        print('')

        # resdir = os.path.join(self.top_resdir,'ana_'+assim_win.tstamp)
        # ensstr = '{:05d}_{:05d}'.format(0,self.ens_size - 1)
        # if not os.path.exists(resdir):
        #     os.makedirs(resdir)
        np.save(os.path.join(resdir,'bkg_mean_xb_'+ensstr+'.npy'),xb.mean(0))
        np.save(os.path.join(resdir,'bkg_anomalies_'+ensstr+'.npy'),xb-xb.mean(0))
        np.save(os.path.join(resdir,'ana_mean_xa_'+ensstr+'.npy'),xa.mean(0))
        np.save(os.path.join(resdir,'ana_anomalies_'+ensstr+'.npy'),xa_anom)
        with open(os.path.join(resdir,'ana_summary_'+ensstr+'.txt'), 'w') as fi:
            print('Assimilation starts at {}'.format(assim_win.tstamp), file=fi)
            print('Ensemble size is {}'.format(Ne), file=fi)
            print('Total obs vector size is {}'.format(Nobs), file=fi)
            print('x_b anomalies from {}'.format(self.bkg_anomalies_from), file=fi)
            if self.bkg_anomalies_from == 'random':
                print('fraction of x_a in x_b anomalies {}'.format(self.xa_anom_wgt), file=fi)
            print('x_a update method {}'.format(self.upd_ana), file=fi)
            if self.infl_ana:
                print('x_a inflation factor {}'.format(self.infl_ana), file=fi)
            print('\nx_b mean\n',xb.mean(axis=0), file=fi)
            print('x_a mean\n',xa.mean(axis=0), file=fi)
            print('\nx_b std\n',xb.std(axis=0,ddof=1), file=fi)
            print('x_a std\n',xa.std(axis=0,ddof=1), file=fi)
            if has_yaml:
                print('\nUser settings for EnKF:\n', file=fi)
                print(yaml.dump(self.settings_dict, sort_keys=False, default_flow_style=False), file=fi)
                if ctrl:
                    if hasattr(ctrl, "settings_dict"):
                        print('User settings for Control:\n', file=fi)
                        print(yaml.dump(ctrl.settings_dict, sort_keys=False, default_flow_style=False), file=fi)

        return xa


class Control:
    """
    Handler of the control and its perturbations for the EnKF applications
    """
    def flatten(self,t):
        """
        Flatten an irregular list of lists, tuples and single elements into a flat list
        """
        out = []
        for item in t:
            if isinstance(item, list):
                out += self.flatten(item)
            elif isinstance(item, tuple):
                out += self.flatten(list(item))
            else:
                out.append(item)
        return out

    def twoples(self,t):
        """
        Range a flat list into a list of len 2 tuples
        """
        if len(t) % 2 != 0:
            raise ValueError("Len of input list is odd: cannot collect two-tuples")
        return [(t[2*i],t[2*i+1]) for i in range(len(t)//2)]

    def __init__(self,settings_dict):
        """
        The class constructor
        $param settings_dict (dict) The dictionary of the settings
        """

        # Store the user settings
        self.settings_dict = settings_dict


        # Reformat keys to lowercase single spacing
        sd = {' '.join(k.lower().split()): v for k, v in settings_dict.items()}

        self.ctrl_size = None
        self.full_size = None
        self.map_switch = None
        self.valid_range = None
        self.in_pert_file = None
        self.pert_law = None
        self.pert_sigma = None
        self.has_reset_bkg = False
        self.reset_bkg = None
        self.has_mean_analysis = False
        self.mean_analysis = None

        if 'perturbations configuration' in sd:
            self.pert_config = sd['perturbations configuration']
        else:
            raise ValueError("Missing 'perturbations configuration' in control settings")

        if 'perturbations mapper' in sd:
            self.pert_mapper = sd['perturbations mapper']
        else:
            raise ValueError("Missing 'perturbations mapper' in control settings")

        if 'perturbations mapper forecast' in sd:
            self.pert_mapper_fct = sd['perturbations mapper forecast']
        else:
            self.pert_mapper_fct = self.pert_mapper

        if 'perturbations anomalies file' in sd:
            self.in_pert_file = sd['perturbations anomalies file']
            if os.path.isfile(self.in_pert_file):
                self.full_size = np.load(self.in_pert_file).shape[1]
                if not self.ctrl_size:
                    self.ctrl_size = self.full_size
            else:
                self.in_pert_file = None

        if 'perturbations law' in sd:
            self.pert_law = np.asarray(self.flatten(sd['perturbations law']))
            self.full_size = len(self.pert_law)
            if not self.ctrl_size:
                self.ctrl_size = self.full_size
        else:
            if not self.in_pert_file:
                raise ValueError("Missing 'perturbations law' in control settings")

        if 'perturbations sigma' in sd:
            if len(self.flatten(sd['perturbations sigma'])) != self.full_size:
                raise ValueError("Inconsistent length of control fields")
            self.ctrl_size = len(sd['perturbations sigma'])
            self.pert_sigma = np.asarray(self.flatten(sd['perturbations sigma']),dtype=np.float64)
        else:
            if not self.in_pert_file:
                raise ValueError("Missing 'perturbations sigma' in control settings")

        if hasattr(self.pert_config,'ctrl_id'):
            if len(self.pert_config.ctrl_id) != self.ctrl_size:
                raise ValueError("Inconsistent length of control fields")
            self.ctrl_id = self.pert_config.ctrl_id

        if hasattr(self.pert_config,'map_switch'):
            if len(self.flatten(self.pert_config.map_switch)) != self.full_size or \
               len(self.pert_config.map_switch) != self.ctrl_size:
                raise ValueError("Inconsistent length of control fields")
            self.map_switch = self.flatten(self.pert_config.map_switch)

        if hasattr(self.pert_config,'valid_range'):
            if len(self.pert_config.valid_range) != self.ctrl_size or \
               len(self.flatten(self.pert_config.valid_range)) != 2*self.full_size:
                raise ValueError("Inconsistent length of control fields")
            self.valid_range = np.asarray(self.twoples(self.flatten(self.pert_config.valid_range)))

        if 'initial background' in sd:
            if len(sd['initial background']) != self.ctrl_size or \
               len(self.flatten(sd['initial background'])) != self.full_size:
                raise ValueError("Inconsistent length of control fields")
            self.xb = np.asarray(self.flatten(sd['initial background']),dtype=np.float64)
        else:
            self.xb = np.full(self.full_size,0.,dtype=np.float64)

        if 'reset background' in sd:
            if len(sd['reset background']) != self.ctrl_size or \
               len(self.flatten(sd['reset background'])) != self.full_size:
                raise ValueError("Inconsistent length of control fields")
            self.reset_bkg = np.asarray(self.flatten(sd['reset background']),dtype=bool)
            self.has_reset_bkg = True

        if 'mean analysis run' in sd:
            if len(sd['mean analysis run']) != self.ctrl_size or \
               len(self.flatten(sd['mean analysis run'])) != self.full_size:
                raise ValueError("Inconsistent length of control fields")
            self.mean_analysis = np.asarray(self.flatten(sd['mean analysis run']),dtype=bool)
            self.has_mean_analysis = True

        if self.map_switch:
            self.active_size = sum(self.map_switch)
            self.pert_sigma = self.pert_sigma[self.map_switch]
            self.pert_law = self.pert_law[self.map_switch]
            self.xb = self.xb[self.map_switch]
            if self.valid_range is not None:
                self.valid_range = self.valid_range[self.map_switch]
            if self.has_reset_bkg:
                self.reset_bkg = self.reset_bkg[self.map_switch]
            if self.has_mean_analysis:
                self.mean_analysis = self.mean_analysis[self.map_switch]
        else:
            self.active_size = self.full_size
