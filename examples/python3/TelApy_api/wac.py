#!/usr/bin/env python3
"""
Example of a TelApy TOMAWAC run (test case bottom_friction)
"""
from os import chdir, environ, getcwd, path

import numpy as np
from mpi4py import MPI

from config import CFGS, update_config
from telapy.api.wac import Tomawac
from vvytel.vnv_api import copy_files


def main(recompile=True):
    """
    Main function of script

    @param recompile (Boolean) If True recompiling user fortran

    @retuns Value of ... at the end of the simulation
    """
    comm = MPI.COMM_WORLD

    update_config()
    val_root = CFGS.get_val_root()

    pwd = getcwd()

    cas_file = path.join(
        val_root, 'tomawac', 'bottom_friction', 'tom_friction.cas'
    )

    ncsize = comm.Get_size()

    dest = 'wac-par' if ncsize > 1 else 'wac-seq'

    vnv_working_dir = copy_files('tomawac', cas_file, dest)

    chdir(vnv_working_dir)

    # Creation of the instance Tomawac
    study = Tomawac('tom_friction.cas',
                    comm=comm, stdout=0, recompile=recompile)
    # Testing construction of variable list
    _ = study.variables

    study.set_case()
    res_name = study.get('MODEL.RESULTFILE')
    study.set('MODEL.RESULTFILE', 'test_api.slf')
    res_name2 = study.get('MODEL.RESULTFILE')
    assert res_name2 == 'test_api.slf'
    study.set('MODEL.RESULTFILE', res_name)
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

        tmp = study.mpi_get_array("MODEL.X")
        study.mpi_set_array("MODEL.X", tmp)
        tmp2 = study.mpi_get_array("MODEL.X")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) < 1e-8

    val = study.get_array("MODEL.BOTTOM")
    # Running gretel
    comm.Barrier()
    # Ending the run
    study.finalize()
    # Instance delete
    del study
    chdir(pwd)

    return val

if __name__ == "__main__":
    VAL1 = main()
    print("First run passed")
    VAL2 = main(recompile=False)
    print("Second run passed")
    assert np.array_equal(VAL1, VAL2)
    print("My work is done")
