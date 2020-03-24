#!/usr/bin/env python3
"""
This script is used to run N simulations of Telemac2d code.
"""
import os
import sys
from telapy.tools.driven_utils import run_shell_cmd, mpirun_cmd

try:
    nproc = int(sys.argv[1])  # number of processors
except:
    try:
        from cpu_cores import CPUCoresCounter
        instance = CPUCoresCounter.factory()
        nproc = instance.get_physical_cores_count()
    except:
        nproc = os.cpu_count()


os.chdir(os.path.join(os.path.expandvars('$HOMETEL'),
                      'examples','python3','telapy_study','telemac2d'))
cmd = mpirun_cmd()
cmd = cmd.replace('<ncsize>', str(nproc))
filename = os.path.join(os.path.expandvars('$HOMETEL'),
                        'examples','python3','telapy_study','telemac2d',
                        'test_ens.py')
cmd = cmd.replace('<exename>', filename)

print('Running in ',os.getcwd())
print('Launching ',cmd)
return_code = run_shell_cmd(cmd)
if return_code != 0:
    raise Exception("\nERROR IN PARALLEL RUN.\n"
                    "THE COMMAND IS : {} \n"
                    " PROGRAM STOP.\n".format(cmd))


