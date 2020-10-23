#!/usr/bin/env python3
"""
This script is used to run N simulations of Telemac2d code.
"""
import os
import sys
import time
from mpi4py import MPI
import numpy as np
from telapy.tools.study_t2d_driven import Telemac2DStudy
from telapy.tools.driven_utils import global_except_hook
from telapy.tools.ensemble_utils import EnsFields, EnsObs
from Garonne import Garonne


def main():
    # Better  handling of MPI exceptions
    sys.excepthook = global_except_hook

    # User defined procedure for model tuning
    model_tuning = Garonne(qramp_ini=1500., qramp_len=86400.).q_ramp

    # Study instanciation settings for all kinds of runs
    settings = {'cas file': os.path.join('input_data', 't2d_garonne_zonal.cas'),
                'mpi procs': 6,
                'res file': 'sortie_gar.slf',
                'user procedure': model_tuning,
                'workdir prefix': os.path.join('workspace', 'test_study_ens')}

    # Study instance
    study = Telemac2DStudy(settings,
                           comm=MPI.COMM_WORLD,
                           log_lvl='INFO')

    # User defined procedure for mapping perturbations (or increment)
    ks_area_file = os.path.realpath(os.path.join('input_data', 'ks_area.txt'))
    pert_mapper = Garonne(ks_area_file=ks_area_file,
                          map_switch={'Ks': [True, True, True, True],
                                      'Q': True}).static_ks_q

    # Set stochastic EnKF
    stochastic_EnKF = True
    # Set verbose EnKF
    verbose_EnKF = False
    # Set Obs std
    # Generate sample perturbations only on master
    ens_first = 0
    ens_size = 10
    ens_pert = []  # Prepared empty on other processors (could be set to None)
    if study.master:
        # Read in perturbations from precomputed base
        db_file = os.path.join('input_data', 'x_train.npy')
        pert_db = np.load(os.path.realpath(db_file))
        if pert_db.shape[0] < ens_first + ens_size - 1:
            raise Exception("Perturbation data base {}\n".format(db_file),
                            "is too small for the required sample ({} to {})".
                            format(ens_first, ens_first + ens_size - 1),
                            " STOP")
        ens_pert = pert_db[ens_first:ens_first + ens_size, :]

        # Validate the pertubation
        if not pert_mapper(None, ens_pert[0], validate=True):
            raise Exception("Perturbation sample {}\n".format(ens_pert[0]),
                            "does not comply with mapper config",
                            pert_mapper(None, None, descr=True),
                            " STOP")

    # Observation locations dictionary
    # 'val' is optional could be of use for assimilation
    obs = {}
    fields = {}
    if study.master:
        obs = {'H': {898: {'pos': [(425697., 246914.),
                                   (417461., 249370.),
                                   (412138., 255882.)],
                           'val': [14.5, 11.4, 10.6],
                           'std': [1.45, 1.14, 1.06]},
                     1202: {'pos': [(425697., 246914.),
                                    (412138., 255880.)],
                            'val': [14.2, 10.6],
                            'std': [1.42, 1.06]},
                     },
               'Z': {600: {'pos': [(425697., 246914.),
                                   (417461., 249370.)],
                           'val': [16.0, 13.4],
                           'std': [1.60, 1.34]},
                     1199: {'pos': [(425697., 246914.),
                                    (417461., 249370.),
                                    (412138., 255882.)],
                            'val': [15.9, 13.3, 10.0],
                            'std': [1.59, 1.33, 1.00]}
                     },
               'Properties': {'time origin': 'model'}  # Time relative to model restart
               }
        fields = {'H': {'timelist': [898, 1800, 2700, 3600],
                        'timefreq': 10800.,
                        'final': True,
                        'pdf plots': {'vmin': 0.0,
                                      'vmax': 20.0},
                        'png plots': {'plot mesh': True,
                                      'plot mean': True,
                                      'plot std': True,
                                      'vmin': 0.0,
                                      'vmax': 20.0,
                                      'vmin std': 0.0,
                                      'vmax std': 2.0}
                        },
                  'Z': {'timefreq': 21600.,
                        'initial': True,
                        'final': True,
                        'pdf plots': {'vmin': 0.0,
                                      'vmax': 100.0}
                        },
                  'Properties': {'time origin': 'model'}  # Time relative to model restart
                  }

    # Ensemble run with a list of perturbations
    if study.master:
        startti = time.time()
    study.ensemble_run({'results dir': 'res_study_ens',
                        'results prefix': 'member',
                        'first member': ens_first,
                        'slf freq': 0,  # Output only final state
                        'png plots': True},
                       ens_pert,
                       pert_mapper,
                       fields,
                       obs)
    if study.master:
        print("Ensemble run took {:.3f} sec.".format(time.time() - startti))

        #AP study.fields.summary('Ensemble run', shapes=True, minmax=True)
        #AP startti = time.time()
        #AP study.fields.save(os.path.join('res_study_ens',
        #AP                                'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first + ens_size - 1)))
        #AP print("Ensemble compressed save took {:.3f} sec.".format(time.time() - startti))
        #AP startti = time.time()
        #AP study.fields.save(os.path.join('res_study_ens',
        #AP                                'ens_fields_{:05d}_{:05d}.pkl'.format(ens_first, ens_first + ens_size - 1)))
        #AP print("Ensemble plain pickle save took {:.3f} sec.".format(time.time() - startti))
        study.Hx.summary('Ensemble obs', shapes=False)

        #AP ens_obs are the observation related fields issued from an ensemble
        #AP In this test they are taken from a single ensemble run
        #AP but they could be loaded from one or more files if offline
        ens_obs = study.Hx
        Ne = len(ens_obs.members)
        Nobs = ens_obs.full_size
        
        #AP We do not need to store a modified misfit and therefore we do not
        #AP need a "per var per time" perturbation.
        #AP The perturbation can be drawn on the flattened vectors and used
        #AP only when 
        # if stochastic_EnKF: 
        #     Obsp_Stoch.summary('Obs Perturbation', shapes=True)
        #     for v in ens_obs.var_list():
        #         for t in ens_obs[v]:
        #             ens_obs[v][t]['Misfit'][:,:] += Obsp_Stoch[v][t]['Pert']  

        #AP ens_obs.store_anomaly('Hx')
        #AP This function is not needed since the mean was already computed
        #AP and the anomaly needs not to be stored but is computed
        #AP per member in the HBHT assembling loop

        if verbose_EnKF:
            print('Total obs vector size is {}'.format(Nobs))
            print('flattened yo\n',ens_obs.flatten('val'))
            print('flattened Hxb\n',ens_obs.flatten('Hx'))

        Hxb = ens_obs.flatten('Hx')
        Hxb_mean = ens_obs.flatten('Hx mean')
        if verbose_EnKF:
            print('flattened Hx mean\n',Hxb_mean)

        HBHT = 0
        for s in range(Ne):
            Hxb_an = Hxb[s,:] - Hxb_mean
            HBHT += np.outer(Hxb_an,Hxb_an)
        HBHT /= (Ne - 1)
        if verbose_EnKF:
            print('HBHT\n',HBHT)
        
        R = np.diag(np.power(ens_obs.flatten('std'),2))
        if verbose_EnKF:
            print ('flattened Obs std',ens_obs.flatten('std'))
            print ('R matrix\n', R)

        Sinv = np.linalg.inv(HBHT+R)
        if verbose_EnKF:
            print ('S inverse matrix\n', Sinv)

        xb = ens_pert
        xb_mean = ens_pert.mean(axis=0)

        BHT = 0
        for s in range(Ne):
            BHT += np.outer(xb[s,:] - xb_mean, Hxb[s,:] - Hxb_mean)
        BHT /= (Ne - 1)
        
        # Kalman gain
        K = np.dot(BHT, Sinv)
        if verbose_EnKF:
            print ('K matrix\n',K)

        # Increments
        d = ens_obs.flatten('Misfit')
        if stochastic_EnKF:
            print('Stochastic EnKF')
            eps_o = np.random.multivariate_normal([0]*Nobs, R, Ne)
            d += eps_o

        xa = np.copy(xb)
        for s in range(Ne):
            xa[s,:] += np.dot(K, d[s,:])
        print('x_b\n',xb)
        print('x_a\n',xa)
            
        
        #AP study.Hx.save(os.path.join('res_study_ens',
        #AP                            'ens_obs_{:05d}_{:05d}.pkl'.format(ens_first, ens_first + ens_size - 1)))
        #AP study.Hx.save(os.path.join('res_study_ens',
        #AP                            'ens_obs_{:05d}_{:05d}.bz2'.format(ens_first, ens_first + ens_size - 1)))
        
    exit()

    # Single run with a single perturbation (first of the list if ens_pert is a list)
    study.single_run({'results dir': 'res_study_sgl',
                      'slf as fields': True},
                     ens_pert,
                     pert_mapper,
                     fields,
                     obs)

    if study.master:
        study.fields.summary('Single run', shapes=True, minmax=True)
        study.Hx.summary('Single run', shapes=True, minmax=True)

    # Single unperturbed run
    study.unperturbed_run({'results dir': 'res_study_unp',
                           'pdf plots': True,
                           'slf freq': 3600},
                          fields,
                          obs)

    if study.master:
        study.fields.summary('Unperturbed run', shapes=True, minmax=True)
        study.Hx.summary('Unperturbed run', shapes=True, minmax=True)


##############################################

if __name__ == '__main__':
    main()
