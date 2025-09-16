#!/usr/bin/env python3
"""
Example of a TelApy ARTEMIS run (test case bj78)
"""
from os import chdir, environ, getcwd, path

import numpy as np
from mpi4py import MPI

from telapy.api.art import Artemis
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

    cas_file = path.join(root, 'examples', 'artemis', 'bj78',
                         'art_bj78.cas')

    ncsize = comm.Get_size()

    dest = 'art-par' if ncsize > 1 else 'art-seq'

    vnv_working_dir = copy_files('artemis', cas_file, dest)

    chdir(vnv_working_dir)

    # Creation of the instance Telemac3d
    study = Artemis(path.basename(cas_file), user_fortran='f90', comm=comm, stdout=0,
                    recompile=recompile)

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

        tmp = study.mpi_get_array("MODEL.X")
        study.mpi_set_array("MODEL.X", tmp)
        tmp2 = study.mpi_get_array("MODEL.X")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) < 1e-8
    val = study.get_array("MODEL.WAVEPHASE")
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
