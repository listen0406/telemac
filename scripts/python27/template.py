#!/usr/bin/env python
"""
Function to run a steering file using the api
"""
# Class Telemac2d import
from __future__ import print_function
from TelApy.api.t2d import Telemac2d
from TelApy.api.t3d import Telemac3d
from TelApy.api.art import Artemis
from TelApy.api.wac import Tomawac
from mpi4py import MPI
from argparse import ArgumentParser

def run(module, steering_file, fortran_file):
    """
    Running a full study

    @param module Name of the module
    @param steering_file Name of the steering file
    @param fortran_file Name of the fortran file
    @param double_run If true running main computation twice
    """
    # Creation of the instance Telemac2d
    comm = MPI.COMM_WORLD
    fortran = None if fortran_file == '' else fortran_file
    if module == "telemac2d":
        study = Telemac2d(steering_file, user_fortran=fortran, comm=comm)
    elif module == "telemac3d":
        study = Telemac3d(steering_file, user_fortran=fortran, comm=comm)
    elif module == "artemis":
        study = Artemis(steering_file, user_fortran=fortran, comm=comm)
    elif module == "tomawac":
        study = Tomawac(steering_file, user_fortran=fortran, comm=comm)
    # Running telemac
    study.set_case()
    study.init_state_default()
    study.run_all_time_steps()
    comm.Barrier()
    study.finalize()
    # Instance delete
    del study

if __name__ == "__main__":
    # Define a parser for the program options
    PARSER = ArgumentParser()
    # Name of the module
    PARSER.add_argument(\
             "module",
             choices=['telemac2d', 'telemac3d', 'artemis', 'tomawac'],
             help="name of the steering file")
    # Name of the steerinf file
    PARSER.add_argument(\
             "steering_file",
             help="name of the steering file")
    # Name of the fortran file
    PARSER.add_argument(\
             "-f", "--fortran-file",
             dest="fortran_file",
             default="",
             help="name of the fortran file")
    # Name of the fortran file
    PARSER.add_argument(\
             "--double-run",
             dest="double_run",
             action="store_true",
             help="Running main computation twice")
    # reading the options
    ARGS = PARSER.parse_args()

    run(ARGS.module, ARGS.steering_file, ARGS.fortran_file)
    if ARGS.double_run:
        run(ARGS.module, ARGS.steering_file, ARGS.fortran_file)

    print("My work is done")
