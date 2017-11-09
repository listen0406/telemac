#!/usr/bin/env python
# Class Telemac2d import
from __future__ import print_function
from TelApy.api.t2d import Telemac2d
from TelApy.api.t3d import Telemac3d
from TelApy.api.art import Artemis
from mpi4py import MPI
from os import  path,environ
from argparse import ArgumentParser
import shutil

def run(module, steering_file, fortran_file, double_run):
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
    # Running telemac
    run_core(study, comm)
    if double_run:
        run_core(study, comm)
    # Instance delete
    del(study)

def run_core(study, comm):
    study.set_case()
    study.init_state_default()
    study.run_all_time_steps()
    comm.Barrier()
    study.finalize()

if __name__=="__main__":
    # Define a parser for the program options
    parser = ArgumentParser()
    # Name of the module
    parser.add_argument("module",
             choices=['telemac2d', 'telemac3d', 'artemis'],
             help="name of the steering file")
    # Name of the steerinf file
    parser.add_argument("steering_file",
             help="name of the steering file")
    # Name of the fortran file
    parser.add_argument("-f","--fortran-file",
             dest="fortran_file",
             default="",
             help="name of the fortran file")
    # Name of the fortran file
    parser.add_argument("--double-run",
             dest="double_run",
             action="store_true",
             help="Running main computation twice")
    # reading the options
    args = parser.parse_args()

    run(args.module, args.steering_file, args.fortran_file, args.double_run)

    print("My work is done")
