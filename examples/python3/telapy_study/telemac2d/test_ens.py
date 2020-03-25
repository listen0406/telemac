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
    settings = {'cas file' : os.path.join('input_data', 't2d_garonne_zonal.cas'),
                'mpi procs': 6,
                'res file' : 'sortie_gar.slf',
                'user file': os.path.join('input_data', 'Princi.f'),
                'user lib' : os.path.join('workspace', 'libuser_fortran.so'),
                'workdir prefix' : os.path.join('workspace','test_study_ens')}

    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    study = Telemac2DStudy(settings,
                           comm=MPI.COMM_WORLD,
                           log_lvl = 'INFO')

    # Access user defined procedure for mapping perturbations (or increment)
    ks_area = os.path.realpath(os.path.join('input_data', 'ks_area.txt'))
    pert_mapper = Garonne(ks_area,
                          name="Garonne",
                          config={'Ks': [True, True, True, True],
                                   'Q': True})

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
                            "is too small for the required sample ({} to {})".format(ens_first, ens_first+ens_size-1),
                            " STOP")
        ens_pert = pert_db[ens_first:ens_first+ens_size,:]
        # Validate the pertubation
        if not pert_mapper.validate_pert(ens_pert[0]):
            raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                            "does not comply with mapper config "+pert_mapper.name,
                            pert_mapper.config,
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
                    }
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
                  }
        }

    if study.master:
        startti = time.time()
    study.ensemble_run({'results dir' : 'res_study_ens',
                        'results prefix' : 'member',
                        'first member' : ens_first,
                        'slf freq': 0,  #Output only final state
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

    study.single_run({'results dir' : 'res_study_sgl',
                      'slf as fields' : True},
                     ens_pert,
                     pert_mapper,
                     fields,
                     obs)

    if study.master:
        study.fields.summary('Single run', shapes=True, minmax=True)
        study.Hx.summary('Single run', shapes=True, minmax=True)

    study.unperturbed_run({'results dir' : 'res_study_unp',
                           'pdf plots' : True},
                          fields,
                          obs)

    if study.master:
        study.fields.summary('Unperturbed run', shapes=True, minmax=True)
        study.Hx.summary('Unperturbed run', shapes=True, minmax=True)

class Garonne():
    """
    Mapper of perturbations for the Garonne basin
    Could be stored in a separate module
    """

    def __init__(self, ks_area="ks_area.txt",
                 name='mapper',
                 config={'Ks': [True, True, True, True], 'Q': True}):
        """
        Constructor
        :param str ks_area full path to the geometry of the pert.
        :param str config dictionary of switches for the active pert.
        """
        self.ks_area = os.path.realpath(ks_area)
        ks_area = np.loadtxt(self.ks_area)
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
        self.name = name
        self.config = config

    def validate_pert(self, pert):
        """
        Validate the contents of a sample perturbation vs the config list
        :param pert list or array for a single perturbation
        """
        pcount = 0
        for v in self.config:
            pcount += np.count_nonzero(np.array(self.config[v],dtype=np.bool))
        return len(pert) == pcount

    def __call__(self, t2d, x_val):
        """ Change the values of Ks and Q

        :param Telemac2d t2d: instance of Telemac2d
        :param list x_val: inputs
        """
        if x_val is None:
            return

        i = 0
        # Perturbations on Strickler - friction coeff at each node ############
        coord_x, coord_y, mesh_tri = t2d.get_mesh()
        if len(self.config['Ks']) == 1 and self.config['Ks'][0]:
            val_ks = x_val[i]
            for i_pts in range(t2d.get('MODEL.NPOIN')):
                t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
            i += 1
        elif len(self.config['Ks']) > 1 and sum(self.config['Ks']) > 0:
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
                if self.config['Ks'][num_zone]:
                    val_ks = x_val[sum(self.config['Ks'][0:num_zone + 1]) - 1]
                    t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
            i += sum(self.config['Ks'])

        # Perturbation on upstream flow rate #################################
        if self.config['Q']:
            val_q = x_val[i]
            t2d.set("MODEL.DEBIT", val_q, i=0)


if __name__ == '__main__':
    main()
