#!/usr/bin/env python3
"""
Example of a telapy sisyphe run (test case glissement)
"""
import sys
from os import path, chdir, environ, getcwd
if(not path.exists(path.join(environ.get('HOMETEL', ''),
                             'builds',
                             environ.get('USETELCFG', ''),
                             'wrap_api'))):
    print("  -> telapy not available doing nothing")
    sys.exit(0)
from telapy.api.sis import Sisyphe
from mpi4py import MPI
import numpy as np

def main():
    """
    Main function of script
    """
    # Creation of the instance Telemac3d
    comm = MPI.COMM_WORLD

    root = environ.get('HOMETEL', path.join('..', '..', '..'))

    pwd = getcwd()

    chdir(path.join(root, 'examples', 'sisyphe', 'glissement'))

    study = Sisyphe("sis_glissement.cas", user_fortran='user_fortran',
                    comm=comm, stdout=0)

    study.set_case()

    study.init_state_default()

    ntimesteps = study.get("MODEL.NTIMESTEPS")
    for _ in range(ntimesteps):
        study.run_one_time_step()
        tmp = study.get_array("MODEL.IKLE")
        study.set_array("MODEL.IKLE", tmp)
        tmp2 = study.get_array("MODEL.IKLE")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) == 0
        tmp = study.get_array("MODEL.BOTTOMELEVATION")
        study.set_array("MODEL.BOTTOMELEVATION", tmp)
        tmp2 = study.get_array("MODEL.BOTTOMELEVATION")
        diff = abs(tmp2 - tmp)
        assert np.amax(diff) < 1e-8

    study.finalize()

    del study

    chdir(pwd)

if __name__ == "__main__":
    main()
    print("First run passed")
    main()
    print("Second run passed")
    print("My work is done")
