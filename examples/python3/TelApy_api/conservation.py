#!/usr/bin/env python3
"""
Example of a telapy telemac2d run (test case gouttedo)
"""
import sys
from os import path, chdir, environ, getcwd
if(not path.exists(path.join(environ.get('HOMETEL', ''),
                             'builds',
                             environ.get('USETELCFG', ''),
                             'wrap_api'))):
    print("  -> telapy not available doing nothing")
    sys.exit(0)

from telapy.api.cpl_t2d_sis import CplT2dSis
from mpi4py import MPI
import numpy as np

def main():
    """
    Main function of script
    """
    comm = MPI.COMM_WORLD

    root = environ.get('HOMETEL', path.join('..', '..', '..'))

    pwd = getcwd()

    chdir(path.join(root, 'examples', 'sisyphe', 'conservation'))

    # Creation of the instance Telemac3d
    study = CplT2dSis('t2d_conservation_api.cas', 'sis_conservation.cas',
                      user_fortran='user_fortran',
                      comm=comm, stdout=0)
    study.set_case()
    # Initalization
    study.init_state_default()
    # Run all time steps
    study.run_all_time_steps()
    # Ending the run
    study.finalize()
    # Instance delete
    del study
    chdir(pwd)

if __name__ == "__main__":
    main()
    print("First run passed")
    main()
    print("Second run passed")
    print("My work is done")
