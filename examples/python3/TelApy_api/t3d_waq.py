#!/usr/bin/env python3
"""
Example of a TelApy TELEMAC-3D-WAQTEL run (test case heat_exchange)
"""
from os import chdir, environ, getcwd, path

import numpy as np
from mpi4py import MPI

from telapy.api.t3d import Telemac3d
from vvytel.vnv_api import copy_files


def main(recompile=True):
    """
    Main function of script

    @param recompile (Boolean) If True recompiling user fortran

    @retuns Value of ... at the end of the simulation
    """
    comm = MPI.COMM_WORLD

    root = environ.get('HOMETEL', path.join('..', '..', '..'))

    pwd = getcwd()

    cas_file = path.join(root, 'examples', 'waqtel', 'heat_exchange',
                         't3d_heat_exchange_rain_wind.cas')
    cpl_cas_file = path.join(root, 'examples', 'waqtel', 'heat_exchange',
                             'waq_steer.cas')

    ncsize = comm.Get_size()

    dest = 't3d_waq-par' if ncsize > 1 else 't3d_waq-seq'

    vnv_working_dir = copy_files('telemac3d', cas_file, dest,
                                 cpl_mod='waqtel',
                                 cpl_cas=cpl_cas_file)

    chdir(vnv_working_dir)

    # Creation of the instance Telemac3d
    study = Telemac3d('t3d_heat_exchange_rain_wind.cas',
                      user_fortran='user_fortran',
                      stdout=0,
                      comm=comm, recompile=recompile)

    # Testing construction of variable list
    _ = study.variables
    study.set_case()
    # Initalization
    study.init_state_default()
    # Run all time steps
    ntimesteps = study.get("MODEL.NTIMESTEPS")
    for _ in range(10):
        study.run_one_time_step()

        tmp = study.get_array("MODEL.IKLE")
        study.set_array("MODEL.IKLE", tmp)
        tmp2 = study.get_array("MODEL.IKLE")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) == 0

        tmp = study.mpi_get_array("MODEL.WATERDEPTH")
        study.mpi_set_array("MODEL.WATERDEPTH", tmp)
        tmp2 = study.mpi_get_array("MODEL.WATERDEPTH")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) < 1e-8
    # Ending the run
    study.finalize()
    # Instance delete
    del study
    chdir(pwd)

    return tmp2

if __name__ == "__main__":
    VAL1 = main()
    print("First run passed")
    VAL2 = main(recompile=False)
    print("Second run passed")
    assert np.array_equal(VAL1, VAL2)
    print("My work is done")
