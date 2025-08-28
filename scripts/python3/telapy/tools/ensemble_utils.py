# coding: utf-8
"""
Dictionaries for ensemble results and their tools
=================================================
"""
import os
import bz2
import pickle
from copy import deepcopy
import numpy as np
import datetime
from math import ceil
from shapely import wkt
from shapely.geometry import MultiPoint, box
from AssimDiags.contour import Contour # for contour extraction
try:
    import geojson as gj
    has_geojson = True
except ImportError:
    has_geojson = False
try:
    import fiona
    has_fiona = True
except ImportError:
    has_fiona = False
try:
    import rasterio as rio
    has_rasterio = True
except ImportError:
    has_rasterio = False

ens_op_time = {'min':-777777, 'max':-888888, 'ave':-999999}
ens_time_op = {-777777:'min', -888888:'max', -999999:'ave'}

class EnsDict(dict):
    """
    Overloading of dictionaries with save/read/merge functions for storing an
    ensemble of objects. Will be further specialized into fields and obs dicts.
    """

    def save(self, pathfile='EnsDict.pkl', var=None, time=None, compress=False):
        """
        Store the contents of the ensemble object dict in a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        outd = self.select(var, time)
        hasops = False
        for v in outd.vars:
            for t in outd[v]:
                if t in ens_time_op:
                    hasops = True
        if hasops:
            outd = deepcopy(self.select(var, time))
            outd.timecode_to_ops()
        if compress:
            with bz2.BZ2File(pathfile, 'w') as sf:
                pickle.dump(outd, sf)
        else:
            with open(pathfile, 'wb') as f:
                pickle.dump(outd, f)

    def read(self, pathfile='EnsDict.pkl', var=None, time=None, compress=False):
        """
        Fill an existing ensemble object dict with the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int or str)  time stamp for selection (int or float or 'min','max','ave')
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        if compress:
            try:
                with bz2.BZ2File(pathfile, 'r') as sf:
                    d_in = pickle.load(sf)
                    for v in d_in:
                        if v != 'Properties':
                            tobs = [t for t in d_in[v]]
                            for t in tobs:
                                if isinstance(t,str) and t.lower() in ens_op_time:
                                    d_in[v][ens_op_time[t.lower()]] = d_in[v].pop(t)
                    self.__init__(d_in.select(var, time))
            except Exception:
                with open(pathfile, 'rb') as f:
                    d_in = pickle.load(f)
                    for v in d_in:
                        if v != 'Properties':
                            tobs = [t for t in d_in[v]]
                            for t in tobs:
                                if isinstance(t,str) and t.lower() in ens_op_time:
                                    d_in[v][ens_op_time[t.lower()]] = d_in[v].pop(t)
                    self.__init__(d_in.select(var, time))
        else:
            with open(pathfile, 'rb') as f:
                d_in = pickle.load(f)
                for v in d_in:
                    if v != 'Properties':
                        tobs = [t for t in d_in[v]]
                        for t in tobs:
                            if isinstance(t,str) and t.lower() in ens_op_time:
                                d_in[v][ens_op_time[t.lower()]] = d_in[v].pop(t)
                self.__init__(d_in.select(var, time))

    @staticmethod
    def load(pathfile='EnsDict.pkl', var=None, time=None, compress=False):
        """
        Create an ensemble object dict from the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        ens_dict = EnsDict()
        ens_dict.read(pathfile, var, time, compress)
        return ens_dict

    def select(self, var=None, time=None):
        """
        Select a variable and or a time stamp from an ensemble dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        if var is None and time is None:
            return self

        outd = None
        if var is not None:
            try:
                outd = EnsDict({var: self[var], 'Properties': self['Properties']})
            except Exception:
                raise ValueError(" Error var {} not in dictionary".format(var))
        if time is not None:
            if var is not None:
                try:
                    outd = EnsDict({var: {time: self[var][time]},
                                    'Properties': self['Properties']})
                except Exception:
                    raise ValueError(" Error time {} not in dictionary".format(time))
            else:
                outd = EnsDict({'Properties': self['Properties']})
                for v in self.var_list():
                    if time in self[v]:
                        outd[v] = {}
                        outd[v][time] = self[v][time]
                if not outd.vars:
                    raise ValueError(" Error time {} not in dictionary".format(time))

        return outd

    def select_daterange(self, begin, end, set_time_origin=None):
        """
        Extract data on given time range
        @param begin (datetime) begin of the extraction interval (included)
        @param end   (datetime) end of the extraction interval (excluded)
        @param set_time_origin (datetime) optional date reference in the resulting dictionary
                                          it is mandatory if the input dict has no explicit origin
        """
        if not isinstance(begin,datetime.datetime) or not isinstance(end,datetime.datetime):
            print("WARNING select_daterange: wrong format for begin or end date. No selection applied.")
            return self
        if set_time_origin:
            if not isinstance(set_time_origin,datetime.datetime):
                try:
                    set_time_origin = datetime.datetime.fromisoformat(set_time_origin)
                except ValueError:
                    print("WARNING select_daterange: wrong format for set_time_origin date. No selection applied.")
                    return self

        if 'Properties' not in self:
            print("WARNING select_daterange: no 'Properties' in input dict. No selection applied.")
            return self

        if 'time origin' not in self['Properties']:
            if not set_time_origin:
                print("WARNING select_daterange: no time origin in input dict and no set_time_origin. No selection applied.")
                return self
            else:
                tori = set_time_origin
                tshift = 0
        else:
            if not isinstance(self['Properties']['time origin'],str):
                if not set_time_origin:
                    print("WARNING select_daterange: no explicit time origin in input dict and no set_time_origin. No selection applied.")
                    return self
                else:
                    tori = set_time_origin
                    tshift = self['Properties']['time origin']
            else:
                if '-' not in self['Properties']['time origin']:
                    if not set_time_origin:
                        print("WARNING select_daterange: no explicit time origin in input dict and no set_time_origin. No selection applied.")
                        return self
                    else:
                        tori = set_time_origin
                        tshift = 0
                else:
                    if not set_time_origin:
                        try:
                            tori = datetime.datetime.fromisoformat(self['Properties']['time origin'])
                            tshift = 0
                        except ValueError:
                            raise ValueError('select_daterange error: wrong string for current time origin {}'.format(set_time_origin))
                    else:
                        try:
                            oldtori = datetime.datetime.fromisoformat(self['Properties']['time origin'])
                        except ValueError:
                            raise ValueError('select_daterange error: wrong string for current time origin {}'.format(set_time_origin))
                        tori = set_time_origin
                        tshift = (tori - oldtori).total_seconds()

        self.ops_to_timecode()
        outd = EnsDict({'Properties': self['Properties']})
        outd['Properties']['time origin'] = tori.isoformat()
        for v in self.var_list():
            outd[v] = {}
            for t in self[v]:
                if not isinstance(t,str) and t>=0.0:
                    time = t - tshift
                    dt = tori+datetime.timedelta(seconds=time)
                    if dt >= begin and dt < end:
                        outd[v][time] = self[v][t]
                else:
                    outd[v][t] = self[v][t]

        return outd

    def ops_to_timecode(self):
        """
        Convert time reduction operator strings to the corresponding timecode.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if isinstance(t,str) and t.lower() in ens_op_time:
                    self[v][ens_op_time[t.lower()]] = self[v].pop(t)

    def timecode_to_ops(self):
        """
        Convert time reduction operator timecodes to the corresponding string.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if t in ens_time_op:
                    self[v][ens_time_op[t]] = self[v].pop(t)

    def check_concat(self, dict):
        """
        Check if two dictionaries have the same layout so that they can be concatenated
        @param dict (EnsDict) input dict
        """
        self.ops_to_timecode()
        dict.ops_to_timecode()
        if self['Properties']['Run'] != 'Ensemble' or dict['Properties']['Run'] != 'Ensemble':
            return False
        if 'Mapper' in self['Properties']:
            if 'Mapper' not in dict['Properties']:
                return False
            if self['Properties']['Mapper'] != dict['Properties']['Mapper']:
                return False
        else:
            if 'Mapper' in dict['Properties']:
                return False
        if np.isin(dict['Properties']['Members'],
                   self['Properties']['Members'],
                   assume_unique=True).any():
            return False
        for v in self.var_list():
            if v not in dict.var_list():
                return False
        for v in self.var_list():
            for t in self[v]:
                if t not in dict[v]:
                    return False
        return True

    def check_merge(self, dict):
        """
        Check if two dictionaries have disjoint layouts so that they can be merged
        @param dict (EnsDict)
        """
        self.ops_to_timecode()
        dict.ops_to_timecode()
        if self['Properties']['Run'] != dict['Properties']['Run']:
            return False
        if 'Mapper' in self['Properties']:
            if 'Mapper' not in dict['Properties']:
                return False
            if self['Properties']['Mapper'] != dict['Properties']['Mapper']:
                return False
        else:
            if 'Mapper' in dict['Properties']:
                return False
        compat = True
        for v in dict.var_list():
            compat = compat and v not in self.var_list()
        if compat:
            return True
        compat = True
        for v in dict.var_list():
            if v in self.var_list():
                compat_v = True
                for t in dict[v]:
                    compat_v = compat_v and t not in self[v]
                compat = compat and compat_v
        return compat

    def merge(self, dict, var=None, time=None):
        """
        Merge contents from another dict optionally selected by var and time
        into the current dict.
        Note: this action add entries for the same set of members
        @param dict (EnsDict) input dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        dict = dict.select(var, time)
        if not self.check_merge(dict):
            raise ValueError('Merge error: input dict not compliant')

        d_out = deepcopy(self)
        for v in dict.var_list():
            if v not in d_out.var_list():
                d_out[v] = dict[v]
            else:
                for t in dict[v]:
                    d_out[v][t] = dict[v][t]

        self.__init__(d_out)

    def update(self, dict):
        """
        Overload update with a full merge to avoid false manipulations
        @param dict (EnsDict) input dict
        """
        self.merge(dict)

    def merge_from(self, pathfile='EnsDict.pkl', var=None, time=None):
        """
        Merge directly from file
        @param pathfile (path) input file
        @param var      (str) variable for selection
        @param time     (int) time stamp for selection (int or float)
        """
        dict = EnsDict.load(pathfile, var, time)
        self.merge(dict)

    def concatenate(self, dict, var=None, time=None, sort=False):
        """
        Update the current dict contents with new members information
        from another dict optionally selected by var and time
        Note: this action add new members to the existing set of entries
        @param dict (EnsDict) input dict
        @param var  (str)     variable for selection
        @param time (int)     time stamp for selection (int or float)
        @param sort (bool)    wheter the members should be sorted
        """
        dict = dict.select(var, time)
        if not self.check_concat(dict):
            raise ValueError('Concatenate error: input dict not compliant')

        d_out = deepcopy(self)
        d_out['Properties']['Members'] = np.concatenate((d_out['Properties']['Members'],
                                                         dict['Properties']['Members']))
        perm = None
        if sort:
            perm = np.argsort(d_out['Properties']['Members'])
            d_out['Properties']['Members'] = d_out['Properties']['Members'][perm]

        d_out['Properties']['Pert'] = np.concatenate((d_out['Properties']['Pert'],
                                                      dict['Properties']['Pert']))
        if sort:
            d_out['Properties']['Pert'] = d_out['Properties']['Pert'][perm, :]
        for v in dict.var_list():
            for t in dict[v]:
                if 'Ensemble' in d_out[v][t]:
                    d_out[v][t]['Ensemble'] = np.concatenate((d_out[v][t]['Ensemble'],
                                                              dict[v][t]['Ensemble']))
                    if sort:
                        d_out[v][t]['Ensemble'] = d_out[v][t]['Ensemble'][perm, :]
                    d_out[v][t]['Ens mean'] = d_out[v][t]['Ensemble'].mean(0)
                    d_out[v][t]['Ens std'] = d_out[v][t]['Ensemble'].std(0,ddof=1)
                if 'Hx' in d_out[v][t]:
                    d_out[v][t]['Hx'] = np.concatenate((d_out[v][t]['Hx'],
                                                        dict[v][t]['Hx']))
                    if sort:
                        d_out[v][t]['Hx'] = d_out[v][t]['Hx'][perm, :]
                    d_out[v][t]['Hx mean'] = d_out[v][t]['Hx'].mean(0)
                    d_out[v][t]['Hx std'] = d_out[v][t]['Hx'].std(0,ddof=1)
                if 'Misfit' in d_out[v][t]:
                    d_out[v][t]['Misfit'] = np.concatenate((d_out[v][t]['Misfit'],
                                                            dict[v][t]['Misfit']))
                    if sort:
                        d_out[v][t]['Misfit'] = d_out[v][t]['Misfit'][perm, :]
                    d_out[v][t]['Misfit mean'] = d_out[v][t]['Misfit'].mean(0)
                    d_out[v][t]['Misfit std'] = d_out[v][t]['Misfit'].std(0,ddof=1)
                if 'Hx anom' in d_out[v][t]:
                    d_out[v][t]['Hx anom'] = d_out[v][t]['Hx'] - d_out[v][t]['Hx mean']
                    if sort:
                        d_out[v][t]['Hx anom'] = d_out[v][t]['Hx anom'][perm, :]
                if 'Nature misfit' in d_out[v][t]:
                    d_out[v][t]['Nature misfit'] = np.concatenate((d_out[v][t]['Nature misfit'],
                                                                   dict[v][t]['Nature misfit']))
                    if sort:
                        d_out[v][t]['Nature misfit'] = d_out[v][t]['Nature misfit'][perm, :]
                    d_out[v][t]['Nature misfit mean'] = d_out[v][t]['Nature misfit'].mean(0)
                    d_out[v][t]['Nature misfit std'] = d_out[v][t]['Nature misfit'].std(0,ddof=1)

        self.__init__(d_out)

    def concatenate_from(self, pathfile='EnsDict.pkl', var=None, time=None, sort=False):
        """
        Concatenate directly from file
        @param pathfile (path) input file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param sort     (bool) wheter the members should be sorted
        """
        dict = EnsDict.load(pathfile, var, time)
        self.concatenate(dict)

    @property
    def vars(self):
        return self.var_list()

    def var_list(self):
        """
        Accessor to an iterable list of variables in an EnsDict
        """
        vars = list(self.keys())
        if 'Properties' in vars:
            vars.remove('Properties')
        return sorted(vars)

    def times_list(self, var):
        """
        Accessor to an iterable list of time stamps for a given variable
        in an EnsDict
        @param var (str) identifier of a variable
        """
        self.ops_to_timecode()
        if var in self:
            return sorted(self[var].keys())
        else:
            return []

    @property
    def members(self):
        return self.members_list()

    def members_list(self):
        """
        Accessor to an iterable list of members idenfitiers in an EnsDict
        """
        if 'Members' in self['Properties']:
            return self['Properties']['Members'].tolist()
        else:
            return None

    def mapper_descr(self):
        """
        Accessor to the mapper name in an EnsDict
        """
        if 'Mapper' in self['Properties']:
            return self['Properties']['Mapper']
        else:
            return None

    def get_perturbation(self, p=None):
        """
        Accessor to the mapper config in an EnsDict
        """
        if 'Pert' in self['Properties']:
            if p is None:
                return self['Properties']['Pert']
            else:
                return self['Properties']['Pert'][p, :]
        else:
            return None

    def summary(self, label='', kind='Ensemble obj', shapes=False, minmax=False):
        """
        Print basic informations about and EnsDict
        @param label  (str)  identifier to be output
        @param kind   (str)  class identifier to be output
        @param shapes (bool) whether to print sizing
        @param minmax (bool) whether to print statistics on field values
        """
        if len(self.var_list()) == 0:
            print('Empty {} {}'.format(kind, label))
            return

        print(kind + ":", label)
        prop = self['Properties']
        if 'Run' in prop:
            print(' Run is {}'.format(prop['Run']))
        else:
            print(' Data dictionnary not from a Run')
        if 'Assimilation length' in prop:
            print(' Assimilation window length {}'.format(prop['Assimilation length']))
        if 'Analysis length' in prop:
            print(' Analysis run length {}'.format(prop['Analysis length']))
        if 'Mapper' in prop:
            print(' Perturbation mapper is', prop['Mapper'])
            if 'Pert' in prop and shapes and minmax:
                print(" Perturbations:  shape {} Min {} Max {}".format(prop['Pert'].shape,
                                                                       np.amin(prop['Pert']),
                                                                       np.amax(prop['Pert'])))
            elif 'Pert' in prop and shapes:
                print(" Perturbations:  shape {}".format(prop['Pert'].shape))
            elif 'Pert' in prop and minmax:
                print(" Perturbations:  Min {} Max {}".format(np.amin(prop['Pert']),
                                                              np.amax(prop['Pert'])))

        if 'Members' in prop and prop['Run'] == 'Ensemble':
            memb = prop['Members']
            lmem = len(memb)
            memmin = np.amin(memb)
            memmax = np.amax(memb)
            if (memmax - memmin + 1) == lmem:
                print(' {} members from {} to {}'.format(lmem, memmin, memmax))
            else:
                print(' Members:', memb)
            if memmin == memb[0] and memmax == memb[-1]:
                print(' Members are sorted')
            else:
                print(' Members are not sorted')
        print(' Variables:', self.var_list())
        if len(self) == 1:
            print(' Times:', sorted(next(iter(self.values())).keys()))
        else:
            print(' Times:')
            for v in self.var_list():
                tori = prop.get('time origin', None)
                if tori:
                    print("  '{}':".format(v), sorted(self[v].keys()), 'time origin: {}'.format(tori))
                else:
                    print("  '{}':".format(v), sorted(self[v].keys()))
        if shapes or minmax:
            print(' Values:')
            for v in self.var_list():
                print("  '{}':".format(v))
                for t in sorted(self[v].keys()):
                    print("   {:6.0f}:".format(t))
                    if 'pos' in self[v][t]:
                        px = np.array([p[0] for p in self[v][t]['pos']], dtype=np.float32)
                        py = np.array([p[1] for p in self[v][t]['pos']], dtype=np.float32)
                        print("        Positions: inside E: {} W: {} S: {} N: {}".format(
                            np.amin(px), np.amax(px), np.amin(py), np.amax(py)))
                    for f in self[v][t]:
                        if f == 'Members' or f == 'pos' or f == 'instr' or f == 'id' or f == 'geom' or f == 'loc' or f == 'noise' or f == 'flag' or f == 'mod bias'\
                           or not isinstance(self[v][t][f],np.ndarray):
                            continue
                        if shapes and minmax:
                            print("        {}:  shape {} Min {} Max {}".format(f, self[v][t][f].shape,
                                                                               np.amin(self[v][t][f]),
                                                                               np.amax(self[v][t][f])))
                        elif shapes:
                            print("        {}:  shape {}".format(f, self[v][t][f].shape))
                        elif minmax:
                            print("        {}:  Min {} Max {}".format(f,
                                                                      np.amin(self[v][t][f]),
                                                                      np.amax(self[v][t][f])))
        print('')


class EnsFields(EnsDict):
    """
    Overloading of dictionaries with save/read/merge functions for storing an
    ensemble of fields of interest
    """

    def save(self, pathfile='EnsFields.pkl', var=None, time=None, compress=False):
        """
        Store the contents of the fields of interest dict in a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        EnsDict.save(self, pathfile, var, time, compress)

    def read(self, pathfile='EnsFields.pkl', var=None, time=None, compress=False):
        """
        Fill a fields of interest dict with the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        EnsDict.read(self, pathfile, var, time, compress)

    @staticmethod
    def load(pathfile='EnsFields.pkl', var=None, time=None, compress=False):
        """
        Create a fields of interest dict from the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        return EnsFields(EnsDict.load(pathfile, var, time, compress))

    def select(self, var=None, time=None):
        """
        Select a variable and or a time stamp from a fields of interest dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        return EnsFields(EnsDict.select(self, var, time))

    def select_daterange(self, begin, end, set_time_origin=None):
        """
        Extract data on given time range from a fields of interest dict
        @param begin (datetime) begin of the extraction interval (included)
        @param end   (datetime) end of the extraction interval (excluded)
        @param set_time_origin (datetime) optional date reference in the resulting dictionary
                                          it is mandatory if the input dict has no explicit origin
        """
        return EnsFields(EnsDict.select_daterange(self, begin, end, set_time_origin))

    def ops_to_timecode(self):
        """
        Convert time reduction operator strings to the corresponding timecode.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if isinstance(t,str) and t.lower() in ens_op_time:
                    self[v][ens_op_time[t.lower()]] = self[v].pop(t)

    def timecode_to_ops(self):
        """
        Convert time reduction operator timecodes to the corresponding string.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if t in ens_time_op:
                    self[v][ens_time_op[t]] = self[v].pop(t)

    def merge(self, dict, var=None, time=None):
        """
        Merge contents from another dict optionally selected by var and time
        into the current dict.
        Note: this action add entries for the same set of members
        @param dict (EnsFields) input dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        EnsDict.merge(self, dict, var, time)

    def update(self, dict):
        """
        Overload update with a full merge to avoid false manipulations
        @param dict (EnsFields) input dict
        """
        EnsDict.merge(self, dict)

    def merge_from(self, pathfile='EnsFields.pkl', var=None, time=None):
        """
        Merge directly from file
        @param pathfile (path) input file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        """
        EnsDict.merge_from(self, pathfile, var, time)

    def concatenate(self, dict, var=None, time=None, sort=False):
        """
        Update the current dict contents with new members information
        from another dict optionally selected by var and time
        Note: this action add new members to the existing set of entries
        @param dict (EnsFields) input dict
        @param var  (str)       variable for selection
        @param time (int)       time stamp for selection (int or float)
        @param sort (bool)      wheter the members should be sorted
        """
        EnsDict.concatenate(self, dict, var, time, sort)

    def concatenate_from(self, pathfile='EnsFields.pkl', var=None, time=None, sort=False):
        """
        Concatenate directly from file
        @param pathfile (path) input file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param sort     (bool) wheter the members should be sorted
        """
        EnsDict.concatenate_from(self, pathfile, var, time, sort)

    def summary(self, label='', shapes=False, minmax=False):
        """
        Print out a minimal information on the fields of interest values
        @param label  (str)  identifier to be output
        @param shapes (bool) whether to print sizing
        @param minmax (bool) whether to print statistics on field values
        """
        EnsDict.summary(self, label, 'Ensemble fields', shapes, minmax)


class EnsObs(EnsDict):
    """
    Overloading of dictionaries with save/read/merge functions for storing an
    ensemble of observed values
    """
    def __str__(self):
        """ String representation of the object """
        string = "EnsObs({\n"
        for k, data in self.items():
            if isinstance(data, dict):
                for t, subdata in data.items():
                    string += f"\t {k}: " + "{ \n"
                    if isinstance(subdata, dict):
                        string += f"\t\t {t}: "+ "{ \n"
                        for k2, val2 in subdata.items():
                            v = np.asarray(val2)
                            if v.ndim > 1:
                                if len(v[0].tolist()) == 2:
                                    if len(val2) > 6:
                                        string += f"\t\t\t{k2:10} | shape({v.shape}): [{val2[0]} {val2[1]} {val2[2]} ... {val2[-3]} {val2[-2]} {val2[-1]}]\n"
                                    else:
                                        tmp = f"\t\t\t{k2:10}: ["
                                        for i in range(len(val2)):
                                            tmp += f"{val2[i]} "
                                        string += tmp[:-1] + "]\n"
                                        del tmp
                                else:
                                    string += f"\t\t\t{k2:10} | shape({v.shape}): {v}\n"
                            else:
                                string += f"\t\t\t{k2:10} | shape({v.shape}): {v}\n"
                    elif isinstance(subdata, list):
                        string += f"\t\t{t:10} | shape({np.array(subdata).shape}): {np.array(subdata)}\n"
                    else:
                        string += f"\t\t{t:10}: {subdata}\n"
                    string += "\t\t}\n"
            elif isinstance(data, list):
                string += f"{k:10} | {np.array(data)}\n"
            string += "\t}\n"
        string += ")"
        return string

    def save(self, pathfile='EnsObs.pkl', var=None, time=None, compress=False):
        """
        Store the contents of the observations dict in a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        EnsDict.save(self, pathfile, var, time, compress)

    def read(self, pathfile='EnsObs.pkl', var=None, time=None, compress=False):
        """
        Fill an observations dict with the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        compress = compress or os.path.splitext(pathfile)[-1] == '.bz2'
        EnsDict.read(self, pathfile, var, time, compress)

    @staticmethod
    def load(pathfile='EnsObs.pkl', var=None, time=None, compress=False):
        """
        Create an observations dict from the contents of a pickle binary file
        @param pathfile (str)  path of the binary file
        @param var      (str)  variable for selection
        @param time     (int)  time stamp for selection (int or float)
        @param compress (bool) toggle bzip2 compression
        """
        return EnsObs(EnsDict.load(pathfile, var, time, compress))

    def select(self, var=None, time=None):
        """
        Select a variable and or a time stamp from an observations dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        return EnsObs(EnsDict.select(self, var, time))

    def select_daterange(self, begin, end, set_time_origin=None):
        """
        Extract data on given time range from an observations dict
        @param begin (datetime) begin of the extraction interval (included)
        @param end   (datetime) end of the extraction interval (excluded)
        @param set_time_origin (datetime) optional date reference in the resulting dictionary
                                          it is mandatory if the input dict has no explicit origin
        """
        return EnsObs(EnsDict.select_daterange(self, begin, end, set_time_origin))

    def ops_to_timecode(self):
        """
        Convert time reduction operator strings to the corresponding timecode.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if isinstance(t,str) and t.lower() in ens_op_time:
                    self[v][ens_op_time[t.lower()]] = self[v].pop(t)

    def timecode_to_ops(self):
        """
        Convert time reduction operator timecodes to the corresponding string.
        (Inplace modifier).
        """

        for v in self.vars:
            tlist = [t for t in self[v]]
            for t in tlist:
                if t in ens_time_op:
                    self[v][ens_time_op[t]] = self[v].pop(t)

    def merge(self, dict, var=None, time=None):
        """
        Merge contents from another dict optionally selected by var and time
        into the current dict.
        Note: this action add entries for the same set of members
        @param dict (EnsObs) input dict
        @param var  (str) variable for selection
        @param time (int) time stamp for selection (int or float)
        """
        EnsDict.merge(self, dict, var, time)

    def update(self, dict):
        """
        Overload update with a full merge to avoid false manipulations
        @param dict (EnsObs) input dict
        """
        EnsDict.merge(self, dict)

    def merge_from(self, pathfile='EnsObs.pkl', var=None, time=None):
        """
        Merge directly from file
        @param pathfile (path) input file
        @param var      (str) variable for selection
        @param time     (int) time stamp for selection (int or float)
        """
        EnsDict.merge_from(self, pathfile, var, time)

    def concatenate(self, dict, var=None, time=None, sort=False):
        """
        Update the current dict contents with new members information
        from another dict optionally selected by var and time
        Note: this action add new members to the existing set of entries
        @param dict (EnsObs) input dict
        @param var  (str)     variable for selection
        @param time (int)     time stamp for selection (int or float)
        @param sort (bool)    wheter the members should be sorted
        """
        EnsDict.concatenate(self, dict, var, time, sort)

    def concatenate_from(self, pathfile='EnsObs.pkl', var=None, time=None, sort=False):
        """
        Concatenate directly from file
        @param pathfile (path)    input file path
        @param var      (str)     variable for selection
        @param time     (int)     time stamp for selection (int or float)
        @param sort     (bool)    whether the members should be sorted
        """
        EnsDict.concatenate_from(self, pathfile, var, time, sort)

    def join(self,dict):
        """
        Create a single EnsObs dictionary by taking in elements of a new EnsObs into
        the current one.
        Note: this is mainly needed for creating the input observation dictionary
        for assimilation by taking in different observations descriptions.
        @param dict (EnsObs) input dict
        """

        self.ops_to_timecode()
        dict.ops_to_timecode()
        tshift = 0.
        if 'Properties' in self and 'Properties' in dict:
            v = 'Properties'
            if 'time origin' in self[v] and 'time origin' in dict[v]:
                if (self[v]['time origin'] == 'model' or self[v]['time origin'] == 'run') and \
                   not (dict[v]['time origin'] == 'model' or dict[v]['time origin'] == 'run'):
                    raise ValueError('Join error: different kind of time origin')
                if (self[v]['time origin'] == 'absolute' or self[v]['time origin'] == 'event') and \
                   not (dict[v]['time origin'] == 'absolute' or dict[v]['time origin'] == 'event'):
                    raise ValueError('Join error: different kind of time origin')
                if isinstance(self[v]['time origin'], str) and not isinstance(dict[v]['time origin'], str):
                    raise ValueError('Join error: different kind of time origin')
                if isinstance(dict[v]['time origin'], str) and not isinstance(self[v]['time origin'], str):
                    raise ValueError('Join error: different kind of time origin')
                if isinstance(self[v]['time origin'], str):
                    if not (self[v]['time origin'] == 'model' or self[v]['time origin'] == 'run') and \
                       not (self[v]['time origin'] == 'absolute' or self[v]['time origin'] == 'event'):
                        try:
                            sdate = datetime.datetime.fromisoformat(self[v]['time origin'])
                        except ValueError:
                            raise ValueError('Join error: wrong string for time origin {}'.format(self[v]['time origin']))
                        try:
                            ddate = datetime.datetime.fromisoformat(dict[v]['time origin'])
                        except ValueError:
                            raise ValueError('Join error: wrong string for time origin {}'.format(dict[v]['time origin']))
                        tshift = (ddate-sdate).total_seconds()
                else:
                    tshift = dict[v]['time origin'] - self[v]['time origin']
            else:
                raise ValueError('Join error: one of the two EnsObs has no time origin')
        else:
            raise ValueError('Join error: one of the two EnsObs has no Properties')

        for v in dict:
            if v in self:
                if v == 'Properties':
                    continue
                for td in dict[v]:
                    if td not in ens_time_op:
                        t = td + tshift
                    else:
                        t = td
                    if t in self[v]:
                        newlen = len(dict[v][td]['pos'])
                        oldlen = len(self[v][t]['pos'])
                        for f in dict[v][td]:
                            if isinstance(dict[v][td][f],np.ndarray):
                                if f not in self[v][t]:
                                    if f != 'mod bias':
                                        self[v][t][f]=np.full(oldlen,np.nan)
                                    else:
                                        self[v][t][f]=np.full(oldlen,0.0,dtype=np.float64)
                                else:
                                    if not isinstance(self[v][t][f],np.ndarray):
                                        self[v][t][f]=np.array(self[v][t][f],
                                                               dtype=dict[v][td][f].dtype)
                                self[v][t][f]=np.hstack((self[v][t][f],dict[v][td][f]))
                            else:
                                if f not in self[v][t]:
                                    if f != 'mod bias':
                                        self[v][t][f]=[None for i in range(oldlen)]
                                    else:
                                        self[v][t][f]=[0.0 for i in range(oldlen)]
                                if isinstance(self[v][t][f],np.ndarray):
                                    self[v][t][f]=np.hstack((self[v][t][f],
                                                             np.array(dict[v][td][f],
                                                                      dtype=self[v][t][f].dtype)))
                                else:
                                    self[v][t][f].extend(dict[v][td][f])
                        for f in self[v][t]:
                            if f not in dict[v][td]:
                                if isinstance(self[v][t][f],np.ndarray):
                                    if f != 'mod bias':
                                        self[v][t][f]=np.hstack((self[v][t][f],
                                                                 np.full(newlen,np.nan)))
                                    else:
                                        self[v][t][f]=np.hstack((self[v][t][f],
                                                                 np.full(newlen,0.0,dtype=np.float64)))
                                else:
                                    if f != 'mod bias':
                                        self[v][t][f]+=[None for i in range(newlen)]
                                    else:
                                        self[v][t][f]+=[0.0 for i in range(newlen)]
                    else:
                        self[v][t] = dict[v][td]
            else:
                self[v]={}
                for td in dict[v]:
                    t = td + tshift
                    self[v][t] = dict[v][td]


    def summary(self, label='', shapes=False, minmax=False):
        """
        Print out a minimal information on the fields of interest values
        @param label  (str)  identifier to be output
        @param shapes (bool) whether to print sizing
        @param minmax (bool) whether to print statistics on field values
        """
        EnsDict.summary(self, label, 'Ensemble observations', shapes, minmax)

    @property
    def full_size(self):
        """
        Returns the global size of the observations stored in the dictionary
        """
        return self.get_flagged_size()

    def get_flagged_size(self, flag=None):
        """
        Returns the size of the observations stored in the dictionary with given flag or not flagged
        @param flag (str) optional value of the 'flag' field for subset selection
        """
        il_sz = 0
        for v in self.vars:
            for t in self[v]:
                if flag and 'flag' in self[v][t]:
                    il_sz += sum(map(lambda x: x is None or x == flag, self[v][t]['flag']))
                else:
                    il_sz += len(self[v][t]['pos'])
        return il_sz

    def store_mean(self, field):
        """
        Store the mean of an ensemble.
        """
        for v in self.vars:
            for t in self[v]:
                if str(field) in self[v][t]:
                    if self[v][t][str(field)].ndim > 1:
                        self[v][t][str(field)+' mean'] = \
                                self[v][t][str(field)].mean(axis=0)


    def store_anomaly(self, field):
        """
        Store the anomaly of an ensemble.
        """
        for v in self.vars:
            for t in self[v]:
                if str(field) in self[v][t]:
                    if self[v][t][str(field)].ndim > 1:
                        if str(field)+' mean' not in self[v][t]:
                            self[v][t][str(field)+' mean'] = \
                                    self[v][t][str(field)].mean(axis=0)
                        self[v][t][str(field)+' anomaly'] = \
                                self[v][t][str(field)] - \
                                self[v][t][str(field)+' mean']

    def flatten(self, field, flag=None):
        """
        Returns the values of the required field as a linearized list or numpy array
        @param field (str) label of the quantity to flatten
        @param flag  (str) optional value of the 'flag' field for subset selection
        """
        fullField = True
        for v in self.vars:
            for t in self[v]:
                if flag and 'flag' in self[v][t]:
                    if flag in self[v][t]['flag']:
                        fullField = fullField and str(field) in self[v][t]
                else:
                    fullField = fullField and str(field) in self[v][t]
        if not fullField:
            print("The field {} is not present for every variable and time".\
                  format(str(field)))
            return None
        
        firstVar = self[self.vars[0]]
        t0 = self.times_list(self.vars[0])[0]
        isnp = isinstance(firstVar[t0][str(field)],np.ndarray)
        if isnp:
            isEns = firstVar[t0][str(field)].ndim > 1
            fieldType = firstVar[t0][str(field)].dtype

            axis = 1 if isEns else 0
            to_flatten = []
            for v in self.vars:
                for t in self[v]:
                    if str(field) in self[v][t]:
                        if flag and 'flag' in self[v][t]:
                            to_del = [i for i, flv in enumerate(self[v][t]['flag']) if flv is not None and flv != flag]
                            to_flatten.append(np.delete(np.array(self[v][t][str(field)],dtype=fieldType), to_del,
                                                        axis = axis))
                        else:
                            to_flatten.append(np.array(self[v][t][str(field)],\
                                                       dtype=fieldType))
            flat = np.concatenate(to_flatten, axis = axis)
        else:
            flat = []
            for v in self.vars:
                for t in self[v]:
                    if str(field) in self[v][t]:
                        if flag and 'flag' in self[v][t]:
                            flat += [val for val, flv in zip(self[v][t][str(field)],self[v][t]['flag'])
                                     if flv is not None and flv == flag]
                        else:
                            flat += self[v][t][str(field)]

        return flat

    def geom2loc(self,resolution=40.0,overwrite=False):
        """
        Converts the MultiPolygon geometry field 'geom' into a set of sampling locations 'loc'
        at a prescribed resolution.
        Uses a multigrid approach for acceleration
        @param resolution (float) resolution of the sampling locations grids in meters
        @param overwrite  (bool)  force overwriting of 'loc' field if already present
        """

        # Multigrid construction of a fine point cloud (three levels)
        if resolution <= 20:
            mgres = [resolution*10]
        else:
            mgres = [resolution*5]
            mgres.insert(0,mgres[-1]*2)
            mgres.insert(0,mgres[-1]*4)

        for v in self.vars:
            for t in self.times_list(v):
                if 'geom' in self[v][t]:
                    if 'loc' in self[v][t]:
                        if overwrite:
                            del self[v][t]['loc']
                        else:
                            continue  #Skip iterate of for t loop
                    self[v][t]['loc'] = []
                    for wkt_geom in self[v][t]['geom']:
                        geom = wkt.loads(wkt_geom)
                        if geom.geom_type == 'Polygon':
                            geoms = [geom]
                        else:
                            geoms = geom.geoms

                        mgxmin, mgymin, mgxmax, mgymax = geom.bounds
                        mgxmax = mgxmin+ceil((mgxmax-mgxmin)/mgres[0])*mgres[0]
                        mgymax = mgymin+ceil((mgymax-mgymin)/mgres[0])*mgres[0]
                        grids=[[box(mgxmin, mgymin, mgxmax, mgymax)]]

                        for i, res in enumerate(mgres):
                            islast = i == len(mgres)-1
                            if islast:
                                plist = []
                            grids.append([])
                            for outer in grids[i]:
                              mgxmin, mgymin, mgxmax, mgymax = outer.bounds
                              for x in np.arange(mgxmin, mgxmax, res):
                                  for y in np.arange(mgymin, mgymax, res):
                                      mgbox = box(x,y,x+res,y+res)
                                      for polygon in geoms:
                                          if mgbox.intersects(polygon):
                                              grids[-1].append(mgbox)
                                              if islast:
                                                  plist.append([])
                                                  for ip, poly in enumerate(geoms):
                                                      if mgbox.intersects(poly):
                                                          plist[-1].append(ip)
                                              break
                        # construct a rectangular mesh on the innermost grid boxes
                        candidates={}
                        for i in range(len(geoms)):
                            candidates[i] = []

                        for ic, cell in enumerate(grids[-1]):
                            bbxmin, bbymin, bbxmax, bbymax = cell.bounds
                            bbxmax = bbxmin+(ceil((bbxmax-bbxmin)/resolution)-0.5)*resolution+0.001
                            bbxmin += 0.5*resolution
                            bbymax = bbymin+(ceil((bbymax-bbymin)/resolution)-0.5)*resolution+0.001
                            bbymin += 0.5*resolution
                            points = []
                            for x in np.arange(bbxmin, bbxmax, resolution):
                                for y in np.arange(bbymin, bbymax, resolution):
                                    points.append((round(x,4), round(y,4)))
                            for ip in plist[ic]:
                                candidates[ip].extend(points)

                        loc = []
                        for ip, polygon in enumerate(geoms):
                            points = MultiPoint(candidates[ip])
                            inter = points.intersection(polygon)
                            if not inter.is_empty:
                                if inter.geom_type == 'Point':
                                    loc.append((inter.x, inter.y))
                                else:
                                    loc.extend([(point.x,point.y) for point in inter.geoms])

                        self[v][t]['loc'].append(loc)


    def strip_loc(self):
        """
        Strips the 'loc' and 'noise' fields from an observation object
        """
        for v in self.vars:
            for t in self.times_list(v):
                if 'loc' in self[v][t]:
                    del self[v][t]['loc']
                if 'noise' in self[v][t]:
                    del self[v][t]['noise']

    def export_with_fiona(self,filename,epsg,isEns=False,fmt=".shp"):
        """
        Exports some information from an EnsObs dict to a shapefile or a gpkg
        @param filename (str) output file
        @param epsg     (int) EPSG code for the coordinate reference system
        @param isEns    (bool) whether the dict is an ensemble or not
        @param fmt      (str) file format, default is .shp, could be ".gpkg" for geopackage
        """
        if not has_fiona:
            return
        
        # Get the GeoJSON FeatureCollection from the EnsObs dict
        gjFeat = self.export_geojson(filename, epsg, isEns, return_data=True)
        if isinstance(gjFeat, None): # if export_geojson failed
            return
        
        # Find out the driver
        if fmt == ".shp": 
            driver = 'ESRI Shapefile'
        elif fmt == ".gpkg":
            driver = 'GPKG'
        else:
            raise ValueError("Unsupported format: {}".format(fmt))
        
        # Create schema if not present
        if "schema" not in gjFeat:
            str_types = ['var', 'datetime', 'instr', 'id', 'flag']
            schema = {
                'geometry': 'Point',
                'properties': {field: 'str' if field in str_types else 'float' 
                               for field in gjFeat.features[0].properties.keys()}
            }
            gjFeat.schema = schema
        
        # Write the GeoJSON features to the specified file format
        with fiona.open(filename, 'w', driver=driver, crs=f"EPSG:{epsg}", schema=gjFeat.schema) as dst:
            for feature in gjFeat.features:
                dst.write(feature)
    
    def export_to_tiff(self,filename,epsg,isEns=False):
        """
        Exports some information from an EnsObs dict to a tif
        This function is specific for raster type observations, like Chan-Vese observation type.
        @param filename (str) output file
        @param epsg     (int) EPSG code for the coordinate reference system
        @param isEns    (bool) whether the dict is an ensemble or not
        """
        def get_data(var, slot, mask_grid, mask, isEns):
            if isEns and var in ["Hx", "Misfit", "Hx anom"]:
                size_ens = len(slot[var])
                ens_grid = np.empty((size_ens, mask_grid.shape[0], mask_grid.shape[1]), dtype=np.float32)
                ens_grid.fill(np.nan)
                for n_mb in range(size_ens):
                    ens_grid[n_mb, mask_grid == True] = np.array(slot[var][n_mb])[mask==1]
                    ens_grid[n_mb, mask_grid == False] = np.nan
                bname = [f"{var} {i:02d}" for i in range(size_ens)]
                return ens_grid, bname
            else:
                # this mean it is a run of a single member, or a mean
                single_grid = np.empty((mask_grid.shape[0], mask_grid.shape[1]), dtype=np.float32)
                single_grid.fill(np.nan)
                single_grid[mask_grid == True] = np.array(slot[var])[mask==1]
                single_grid[mask_grid == False] = np.nan
                bname = var
                return single_grid, bname
                
        if not has_rasterio:
            return
        
        # Create specific folder for the output files
        folder = filename.split('.')[0]
        fname = filename.split('/')[-1].split('.')[0]
        if not os.path.exists(folder):
            os.makedirs(folder)
        
        has_refdate = 'Properties' in self
        if has_refdate:
            has_refdate = has_refdate and 'time origin' in self['Properties']
        if has_refdate:
            try:
                refdate = datetime.datetime.fromisoformat(self['Properties']['time origin'])
            except ValueError:
                has_refdate = False

        crs = {"type": "name",
                "properties": {"name": "urn:ogc:def:crs:EPSG::{}".format(epsg)}}
        
        Featlist = []
        for v in self.vars:
            for t in self.times_list(v):
                if t not in ens_time_op and has_refdate:
                    ctime = refdate+datetime.timedelta(seconds=t)
                if 'flag' not in self[v][t]:
                    self[v][t]['flag'] = ['assim' for i in range(len(self[v][t]['pos']))]
                if 'instr' not in self[v][t]:
                    self[v][t]['instr'] = ['in situ' for i in range(len(self[v][t]['pos']))]
                
                is_chv = ["Chan Vese" in self[v][t]['id'][i] for i in range(len(self[v][t]['pos']))]
                if not all(is_chv): # no Chan-Vese observations in this time step and variable
                    continue
                
                slot = self[v][t]
                # For each id_zone in the Chan-Vese observations create a raster with specific data
                ids = [' '.join(k.lower().split()) for k in slot['id']]
                chv_id_2 = np.unique(ids).tolist()
                for idx, area in enumerate(chv_id_2):
                    bounds = slot['bounds'][idx]
                    nx = slot['nx'][idx]
                    ny = slot['ny'][idx]
                    mask = (np.array(ids) == area) * 1
                    selected_pos = np.array(slot['pos'])[mask == 1]

                    # Get the grid from "val"
                    val_grid, mask_grid, XY_grid = Contour.create_contour_from_grid(
                        bounds,
                        ny,
                        nx,
                        np.array(slot['val'])[mask == 1], 
                        selected_pos, 
                        return_grid=True,
                        return_mask=True
                        )
                    val_grid = val_grid.get_contour().astype(np.float32)
                    val_grid[mask_grid==False] = np.nan  # Set the mask to NaN
                    band_name = ["val"]
                    band_data = [val_grid]
                    
                    if "Hx mean" in slot:
                        bdata, bname = get_data("Hx mean", slot, mask_grid, mask, isEns)
                        band_data.append(bdata)
                        band_name.append(bname)
                            
                    if "Misfit mean" in slot:
                        bdata, bname = get_data("Misfit mean", slot, mask_grid, mask, isEns)
                        band_data.append(bdata)
                        band_name.append(bname)
                        
                    if "Hx" in slot:
                        bdata, bname = get_data("Hx", slot, mask_grid, mask, isEns)
                        band_data.append(bdata)
                        band_name.append(bname)
                        
                    if "Misfit" in slot:
                        bdata, bname = get_data("Misfit", slot, mask_grid, mask, isEns)
                        band_data.append(bdata)
                        band_name.append(bname)
                        
                    if "Hx anom" in slot:
                        bdata, bname = get_data("Hx anom", slot, mask_grid, mask, isEns)
                        band_data.append(bdata)
                        band_name.append(bname)
                    # Create the transform data
                    xmin, ymin, xmax, ymax = bounds
                    transform = rio.transform.from_bounds(
                        xmin, ymin, xmax, ymax, nx, ny
                    )
                    # Create the metadata
                    metadata = {
                        'driver': 'GTiff',
                        'count': len(band_data),
                        'dtype': val_grid.dtype,
                        'width': nx,
                        'height': ny,
                        'crs': f"EPSG:{epsg}",
                        'transform': transform,
                        'nodata': np.nan,
                        }
                    if isEns:
                        metadata['description'] = 'Ensemble observations'
                    else:
                        metadata['description'] = 'Observations'
                    
                    metadata['tags'] = {
                        'var': v,
                        'time': t,
                        'id': area.split(' ')[-1],
                        }
                    if t not in ens_time_op and has_refdate:
                        metadata['tags']['datetime'] = ctime.isoformat()
                    
                    #adapt the filename to include variable, time, and id
                    if t in ens_time_op:
                        time_str = ctime.isoformat() if has_refdate else ens_time_op[t]
                    else:
                        time_str = ctime.isoformat() if has_refdate else str(int(t))
                    tmp_filename = f"{folder}/{fname}_{v}_{time_str}_{area.split(' ')[-1]}.tif"
                    
                    # flatten band_data and band_name if they are lists
                    flat_band_data = []
                    flat_band_name = []
                    for i, (band, bname) in enumerate(zip(band_data, band_name)):
                        if isinstance(bname, list):
                            for j, (sub_band, sub_bname) in enumerate(zip(band, bname)):
                                # check for nan values in sub_band
                                sub_band = np.array(sub_band, dtype=metadata['dtype'])
                                sub_band[mask_grid == False] = np.nan
                                flat_band_data.append(sub_band)
                                flat_band_name.append(sub_bname)
                        else:
                            band = np.array(band, dtype=metadata['dtype'])
                            band[mask_grid == False] = np.nan
                            flat_band_data.append(band)
                            flat_band_name.append(bname)
                    band_data = flat_band_data
                    band_name = flat_band_name
                    # update metadata with the flattened band names
                    metadata['tags']['bands'] = band_name
                    metadata['count'] = len(band_data)
                    # Write the raster data to a GeoTIFF file
                    with rio.open(tmp_filename, 'w', **metadata) as dst:
                        for i, band in enumerate(band_data):
                            dst.write(band.astype(metadata['dtype']), i + 1)
                            dst.set_band_description(i + 1, band_name[i])

        # If we reach here, export was successful
        print(f"Exported observations to folder {folder} as GeoTIFF files.")
                            
            
                    
                    
    def export_geojson(self,filename,epsg,isEns=False,return_data=False):
        """
        Exports some information from an EnsObs dict to a tif
        @param filename (str) output file
        @param epsg     (int) EPSG code for the coordinate reference system
        @param isEns    (bool) whether the dict is an ensemble or not
        """
        if not has_geojson:
            return
        
        has_refdate = 'Properties' in self
        if has_refdate:
            has_refdate = has_refdate and 'time origin' in self['Properties']
        if has_refdate:
            try:
                refdate = datetime.datetime.fromisoformat(self['Properties']['time origin'])
            except ValueError:
                has_refdate = False

        crs = {"type": "name",
                "properties": {"name": "urn:ogc:def:crs:EPSG::{}".format(epsg)}}

        Featlist = []
        for v in self.vars:
            for t in self.times_list(v):
                if t not in ens_time_op and has_refdate:
                    ctime = refdate+datetime.timedelta(seconds=t)
                if 'flag' not in self[v][t]:
                    self[v][t]['flag'] = ['assim' for i in range(len(self[v][t]['pos']))]
                if 'instr' not in self[v][t]:
                    self[v][t]['instr'] = ['in situ' for i in range(len(self[v][t]['pos']))]
                for i in range(len(self[v][t]['pos'])):
                    point = gj.Point([self[v][t]['pos'][i][0],self[v][t]['pos'][i][1]])
                    if t not in ens_time_op and has_refdate:
                        properties = {"var":v,"datetime":ctime.isoformat(),"time":t}
                    else:
                        if t in ens_time_op:
                            properties = {"var":v,"time":ens_time_op[t]}
                        else:
                            properties = {"var":v,"time":t}
                    exception_tuple = (
                        "Hx", "Misfit", 'Nature misfit', 'Hx anom',
                        'pos', 'loc', 'noise', 'geom', 
                        'bounds', 'nx', 'ny', 'Binary mean' # Chan-Vese specific
                        )
                    for field in self[v][t]:
                        if isEns and (field in exception_tuple):
                            continue
                        if not isEns and (field in exception_tuple):
                            continue
                        if not self[v][t]['flag'][i]:
                            self[v][t]['flag'][i] = 'assim'
                        if not self[v][t]['instr'][i]:
                            self[v][t]['instr'][i] = 'in situ'
                        if field not in exception_tuple: #QB: does this test is still useful?
                            if self[v][t][field][i] is not None:
                                if not isinstance(self[v][t][field][i],str):
                                    if isinstance(self[v][t][field],np.ndarray) and \
                                                self[v][t][field].ndim == 2:
                                        for j in range(self[v][t][field].shape[0]):
                                            if not np.isnan(self[v][t][field][j,i]):
                                                properties[field+'_'+str(j).zfill(5)] = \
                                                self[v][t][field][j,i]
                                    else:
                                        if not np.isnan(self[v][t][field][i]):
                                            properties[field] = self[v][t][field][i]
                                else:
                                    properties[field] = self[v][t][field][i]

                    Featlist.append(gj.Feature(geometry=point, properties=properties))

        gjFeat=gj.FeatureCollection(Featlist,crs=crs)
        if not return_data:
            with open(filename, 'w') as outfile:
                gj.dump(gjFeat,outfile)
        else:
            return gjFeat
    
    
    def export(self,filename,epsg=27563):
        """
        Exports some information from an EnsObs dict to a geojson or a shapefile
        @param filename (str) output file
        """
        fnam, fmt = os.path.splitext(filename)

        isEns = 'Properties' in self
        if isEns:
            isEns = isEns and 'Run' in self['Properties']
        if isEns:
            isEns = isEns and self['Properties']['Run'].lower() == 'ensemble'

        if fmt == '.geojson':
            self.export_geojson(filename,epsg,isEns)
        
        elif fmt == '.gpkg' or fmt == ".shp":
            self.export_with_fiona(filename,epsg,isEns,fmt)
        
        elif fmt == '.tif':
            self.export_to_tiff(filename,epsg,isEns,)
            
        else:
            print("EnsObs export error: no export for {} format".format(fmt))
            return

    def clean_values(self):
        """
        Remove the observation values and rmse from an EnsObs object
        """
        for v in self.vars:
            for t in self.times_list(v):
                if 'val' in self[v][t]:
                    del self[v][t]['val']
                if 'tru' in self[v][t]:
                    del self[v][t]['tru']
                if 'std' in self[v][t]:
                    del self[v][t]['std']
                if 'Hx' in self[v][t]:
                    del self[v][t]['Hx']
                if 'Hx mean' in self[v][t]:
                    del self[v][t]['Hx mean']
                if 'Hx anom' in self[v][t]:
                    del self[v][t]['Hx anom']
                if 'Misfit' in self[v][t]:
                    del self[v][t]['Misfit']
                if 'Misfit mean' in self[v][t]:
                    del self[v][t]['Misfit mean']
                if 'Nature misfit' in self[v][t]:
                    del self[v][t]['Nature misfit']
                if 'Nature misfit mean' in self[v][t]:
                    del self[v][t]['Nature misfit mean']


    def values_from(self,in_obs):
        """
        Inherit the observation values and optionally rmse from an EnsObs object
        @param in_obs
        """
        for v in self.vars:
            if v in in_obs.vars:
                for t in self.times_list(v):
                    if t in in_obs.times_list(v):
                        if 'val' in in_obs[v][t]:
                            self[v][t]['val'] = in_obs[v][t]['val']
                        if 'tru' in in_obs[v][t]:
                            self[v][t]['tru'] = in_obs[v][t]['tru']
                        if 'std' in in_obs[v][t]:
                            self[v][t]['std'] = in_obs[v][t]['std']


    def flags_from(self,in_obs):
        """
        Inherit the observation flags from an EnsObs object
        @param in_obs
        """
        if 'Chan Vese' in in_obs['Properties']:
            self['Properties']['Chan Vese'] = in_obs['Properties']['Chan Vese']
        for v in self.vars:
            if v in in_obs.vars:
                for t in self.times_list(v):
                    if t in in_obs.times_list(v):
                        if 'flag' in in_obs[v][t]:
                            self[v][t]['flag'] = in_obs[v][t]['flag']
