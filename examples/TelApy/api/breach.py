#!/usr/bin/env python
"""
Example of a TelApy telemac2d run (test case breach)
"""
# Class Telemac2d import
from TelApy.api.t2d import Telemac2d
from mpi4py import MPI
from os import path, chdir, environ, getcwd

def main():
    """
    Main function of script
    """
    # Creation of the instance Telemac3d
    comm = MPI.COMM_WORLD

    root = environ.get('HOMETEL', path.join('..', '..', '..'))

    pwd = getcwd()

    chdir(path.join(root, 'examples', 'telemac2d', 'breach'))

    t2d = Telemac2d('t2d_breach.cas', comm=comm)
    t2d.set_case()
    # Initalization
    t2d.init_state_default()
    # Run all time steps
    t2d.run_all_time_steps()
    # Running gretel
    comm.Barrier()
    # Ending the run
    t2d.finalize()
    # Instance delete
    del t2d
    chdir(pwd)

if __name__ == "__main__":
    main()
