#!/usr/bin/env python3
"""
This script is used to run N simulations of Telemac2d code.
"""
import os
import sys
import time
from mpi4py import MPI
import numpy as np
from shapely.geometry import Point, Polygon
from telapy.tools.study_t2d_driven import Telemac2DStudy
from telapy.tools.driven_utils import global_except_hook
from telapy.tools.ensemble_utils import EnsFields, EnsObs

def main():
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # User defined procedure for model tuning
    model_tuning = Garonne(qramp_ini=1500., qramp_len=86400.).Qramp

    # Study instanciation settings for all kinds of runs
    settings = {'cas file'       : os.path.join('input_data', 't2d_garonne_zonal.cas'),
                'mpi procs'      : 6,
                'res file'       : 'sortie_gar.slf',
                'user procedure' : model_tuning,
                'workdir prefix' : os.path.join('workspace','test_study_ens')}

    # Study instance
    study = Telemac2DStudy(settings,
                           comm=MPI.COMM_WORLD,
                           log_lvl = 'INFO')

    # User defined procedure for mapping perturbations (or increment)
    ks_area_file = os.path.realpath(os.path.join('input_data', 'ks_area.txt'))
    pert_mapper = Garonne(ks_area_file = ks_area_file,
                          map_switch = {'Ks': [True, True, True, True],
                                        'Q': True}).Static_Ks_Q

    # Generate sample perturbations only on master
    ens_first = 0
    ens_size = 6
    ens_pert = [] # Prepared empty on other processors (could be set to None)
    if study.master:
        # On the fly generation
        # import openturns as ot
        # dists_ot = [ot.Uniform(13., 19.),
        #             ot.Uniform(35., 55.),
        #             ot.Uniform(28., 48.),
        #             ot.Uniform(30., 50.),
        #             ot.Normal(8490., 700.)]
        # ot_pert = ot.LHSExperiment(ot.ComposedDistribution(dists_ot),
        #                            ens_size, True, True).generate()
        # ens_pert = np.array(ot_pert)
        #
        # Read in from precomputed base
        db_file = os.path.join('input_data', 'x_train.npy')
        pert_db = np.load(os.path.realpath(db_file))
        if pert_db.shape[0] < ens_first+ens_size-1:
            raise Exception("Perturbation data base {}\n".format(db_file),
                            "is too small for the required sample ({} to {})".\
                            format(ens_first, ens_first+ens_size-1),
                            " STOP")
        ens_pert = pert_db[ens_first:ens_first+ens_size,:]

        # Validate the pertubation
        if not pert_mapper(None,ens_pert[0],validate=True):
            raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                            "does not comply with mapper config",
                            pert_mapper(None,None,descr=True),
                            " STOP")

    # Observation locations dictionary
    # 'val' is optional could be of use for assimilation
    obs = {}
    fields = {}
    if study.master:
        obs = {'H': {  898: {'pos': [(425697., 246914.),
                                     (417461., 249370.),
                                     (412138., 255882.)],
                             'val': [14.5, 11.4, 10.6]},
                      1202: {'pos': [(425697., 246914.),
                                     (412138., 255880.)]}
                    },
               'Z': {  600: {'pos': [(425697., 246914.),
                                     (417461., 249370.)]},
                      1199: {'pos': [(425697., 246914.),
                                     (417461., 249370.),
                                     (412138., 255882.)]}
                    },
               'Properties' : {'time origin' : 'model'} # Time relative to model restart
              }
        fields = {'H' : {'timelist' : [898, 1800, 2700, 3600],
                         'timefreq' : 10800.,
                         'final' : True,
                         'png plots' : {'plot mesh': True,
                                        'plot mean': True,
                                        'plot std' : True,
                                        'vmin' :  0.0,
                                        'vmax' : 20.0,
                                        'vmin std' : 0.0,
                                        'vmax std' : 2.0}
                         },
                  'Z' : {'timefreq' : 21600.,
                         'final' : True,
                         'pdf plots' : {'vmin' : 0.0,
                                        'vmax' : 100.0}
                        },
                  'Properties' : {'time origin' : 'model'} # Time relative to model restart
                  }

    # Ensemble run with a list of perturbations
    if study.master:
        startti = time.time()
    study.ensemble_run({'results dir' : 'res_study_ens',
                        'results prefix' : 'member',
                        'first member' : ens_first,
                        'slf freq': 0,  # Output only final state
                        'png plots' : True},
                       ens_pert,
                       pert_mapper,
                       fields,
                       obs)
    if study.master:
        print ("Ensemble run took {:.3f} sec.".format(time.time()-startti))

        study.fields.summary('Ensemble run', shapes=True, minmax=True)
        startti = time.time()
        study.fields.save(os.path.join('res_study_ens',
                                       'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)))
        print ("Ensemble compressed save took {:.3f} sec.".format(time.time()-startti))
        startti = time.time()
        study.fields.save(os.path.join('res_study_ens',
                                        'ens_fields_{:05d}_{:05d}.pkl'.format(ens_first, ens_first+ens_size-1)))
        print ("Ensemble plain pickle save took {:.3f} sec.".format(time.time()-startti))
        study.Hx.summary('Ensemble obs', shapes=True)
        study.Hx.save(os.path.join('res_study_ens',
                                   'ens_obs_{:05d}_{:05d}.pkl'.format(ens_first, ens_first+ens_size-1)))
        study.Hx.save(os.path.join('res_study_ens',
                                   'ens_obs_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)))

    # Single run with a single perturbation (first of the list if ens_pert is a list)
    study.single_run({'results dir' : 'res_study_sgl',
                      'slf as fields' : True},
                     ens_pert,
                     pert_mapper,
                     fields,
                     obs)

    if study.master:
        study.fields.summary('Single run', shapes=True, minmax=True)
        study.Hx.summary('Single run', shapes=True, minmax=True)

    # Single unperturbed run
    study.unperturbed_run({'results dir' : 'res_study_unp',
                           'pdf plots' : True},
                          fields,
                          obs)

    if study.master:
        study.fields.summary('Unperturbed run', shapes=True, minmax=True)
        study.Hx.summary('Unperturbed run', shapes=True, minmax=True)

class Garonne():
    """
    User defined procedures for a specific modelled case
    """

    def __init__(self,
                 **kwargs):
        """
        Constructor
        :param dict kwargs dynamic keyworded arguments
        """
        # Transform all the keyword pairs into object attributes
        self.__dict__.update(kwargs)

        # Initialization of Strickler zones
        if 'ks_area_file' in kwargs:
            ks_area = np.loadtxt(os.path.realpath(self.ks_area_file))
            x_1 = ks_area[0:314, 1]
            y_1 = ks_area[0:314, 2]
            x_2 = ks_area[314:932, 1]
            y_2 = ks_area[314:932, 2]
            x_3 = ks_area[932:1963, 1]
            y_3 = ks_area[932:1963, 2]
            z_1 = [[x_1[i], y_1[i]] for i, _ in enumerate(x_1)]
            z_2 = [[x_2[i], y_2[i]] for i, _ in enumerate(x_2)]
            z_3 = [[x_3[i], y_3[i]] for i, _ in enumerate(x_3)]
            self.ks_zones = [Polygon(z_1), Polygon(z_2), Polygon(z_3)]


    def Qramp(self, t2d, descr=False):
        """
        Imposes a linearly increasing initial discharge
        :param  Telemac2d t2d: instance of Telemac2
        :param bool descr: if True returns a description string and returns
        """
        if descr:
            return "Garonne.Qramp linear discharge increase from {} in {} sec.".\
                format(self.qramp_ini, self.qramp_len)

        lt = t2d.get('MODEL.LT')
        if lt == 0:
            self.tini = t2d.get('MODEL.AT')
            self.qimp = t2d.get('MODEL.DEBIT', i=0)
        rt = t2d.get('MODEL.AT') - self.tini
        if rt > self.qramp_len:
            return
        if rt < self.qramp_len:
            qpre = self.qramp_ini+((self.qimp-self.qramp_ini)*rt/self.qramp_len)
        elif rt == self.qramp_len:
            qpre = self.qimp
        t2d.set('MODEL.DEBIT', qpre, i=0)

    def Static_Ks_Q(self, t2d, x_val, descr=False, validate=False):
        """
        Mapper of perturbations of Ks and Q for the Garonne basin
        without time dependency
        :param Telemac2d t2d: instance of Telemac2
        :param list x_val: inputs
        :param bool descr: if True returns a description string and returns
        """

        if descr:
            return "Garonne.Static_Ks_Q mapper with switches {}".format(str(self.map_switch))

        def validate_pert(self, pert):
            """
            Validate the contents of a sample perturbation vs the config list
            :param pert list or array for a single perturbation
            """
            pcount = 0
            for v in self.map_switch:
                pcount += np.count_nonzero(np.array(self.map_switch[v],dtype=np.bool))
            return len(pert) == pcount

        if validate:
            return validate_pert(self, x_val)

        if x_val is None:
            return

        # Time coordinates for time dependent perturbations
        if t2d.get('MODEL.LT') == 0:
            self.at0 = t2d.get('MODEL.AT') # Absolute time origin
            self.dt  = t2d.get('MODEL.DT') # Time step duration
        lt = t2d.get('MODEL.LT')           # Current time step
        at = t2d.get('MODEL.AT')           # Current absolute time
        rt = at - self.at0                 # Current relative time

        # Time independent perturbations
        if lt == 0:
            i = 0
            # Perturbations on Strickler - friction coeff at each node ############
            coord_x, coord_y, mesh_tri = t2d.get_mesh()
            if len(self.map_switch['Ks']) == 1 and self.map_switch['Ks'][0]:
                val_ks = x_val[i]
                for i_pts in range(t2d.get('MODEL.NPOIN')):
                    t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
                i += 1
            elif len(self.map_switch['Ks']) > 1 and sum(self.map_switch['Ks']) > 0:
                for i_pts in range(t2d.get('MODEL.NPOIN')):
                    p_xy = Point(coord_x[i_pts], coord_y[i_pts])
                    if p_xy.within(self.ks_zones[0]):
                        num_zone = 1  # lit mineur amont
                    elif p_xy.within(self.ks_zones[1]):
                        num_zone = 2  # lit mineur milieu
                    elif p_xy.within(self.ks_zones[2]):
                        num_zone = 3  # lit mineur aval
                    else:
                        num_zone = 0  # lit majeur
                    if self.map_switch['Ks'][num_zone]:
                        val_ks = x_val[sum(self.map_switch['Ks'][0:num_zone + 1]) - 1]
                        t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
                i += sum(self.map_switch['Ks'])

            # Perturbation on upstream flow rate #################################
            if self.map_switch['Q']:
                val_q = x_val[i]
                t2d.set("MODEL.DEBIT", val_q, i=0)

##############################################

if __name__ == '__main__':
    main()
