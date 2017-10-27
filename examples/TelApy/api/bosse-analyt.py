#!/usr/bin/env python
from TelApy.api.sis import Sisyphe
import sys
from mpi4py import MPI
import os
from os import path, chdir, environ, getcwd
# Creation of the instance Telemac3d
comm = MPI.COMM_WORLD

root = environ.get('HOMETEL',path.join('..', '..', '..'))

pwd = getcwd()

chdir(path.join(root,'examples','sisyphe','bosse-analyt'))

sis = Sisyphe("sis_bosse.cas",user_fortran='user_fortran')

rank = comm.Get_rank()
ncsize = comm.Get_size()

sis.set_case()

varnames,varinfo = sis.list_variables()
for name,info in zip(varnames,varinfo):
    print name
    print info

sis.init_state_default()

sis.run_all_time_steps()

sis.finalize()

del(sis)

chdir(pwd)
