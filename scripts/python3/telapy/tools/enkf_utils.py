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
    @ param inperiod (int or float or str) input duration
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
        else:
            self.forecast_length = None
            
        self.first_time = (self.first_date - self.time_origin).total_seconds()
        self.run_length = self.balance_length + self.assim_length

    def atDate(self, date):
        """
        Update the assimilation widow for a given date, rounded to the closest assimilation date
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
        if self.balance_length > 0:
            self.tstamp += '-'+isodate.duration_isoformat(dt.timedelta(seconds=self.balance_length))
        self.tstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.assim_length))
        if cycle > 0:
            self.prevtstamp = (self.current_date-dt.timedelta(seconds=self.analysis_length)).isoformat()
            if self.balance_length > 0:
                self.prevtstamp += '-'+isodate.duration_isoformat(dt.timedelta(seconds=self.balance_length))
            self.prevtstamp += '+'+isodate.duration_isoformat(dt.timedelta(seconds=self.assim_length))
        else:
            self.prevtstamp = None
        self.run_range = (self.restart_date, self.end_assim_date)
        self.run_time_range = (self.restart_time, self.end_assim_time)
        self.balance_time_range = (self.restart_time, self.current_time)
        self.balance_range = (self.restart_date, self.current_date)
        self.balance_time_range = (self.restart_time, self.current_time)
        self.assim_range = (self.current_date, self.end_assim_date)
        self.assim_time_range = (self.current_time, self.end_assim_time)
        self.analysis_range = (self.current_date, self.end_ana_date)
        self.analysis_time_range = (self.current_time, self.end_ana_time)
        if self.forecast_length:
            self.forecast_range = (self.forecast_date, self.end_fct_date)

            
"""

Classes and Functions:

TO DO:

Run setting:

get an updated window object
    the top results directory
    the single or ensemble analysis switch (ens by default)
    etc.
computes
    analysis restart dir
    analysis results directory
    ensemble restart dir
    ensemble results dir
    forecast restart dir
    forecast results dir
    etc. 

returns the dict settings for run or ana [or tru] [[or fct]]


Perturbations:
- 


"""
