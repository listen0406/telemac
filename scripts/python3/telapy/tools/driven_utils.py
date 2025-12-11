# coding: utf-8
"""
Tools for driven studies parallel run and cmd executions
========================================================
"""
import os
import re
import subprocess

from configuration.cfg import get_config
from execution.get import get_mpi_cmd


def shell_cmd(cmd):
    """
    execute the command cmd, trapping the possible errors
    @param cmd (str) the command
    """
    # abort = False
    process = subprocess.Popen(cmd, shell=True, stdin=None,
                               stdout=subprocess.PIPE)

    (stdout, stderr) = process.communicate()
    del stderr
    return stdout, process.returncode


def mpirun_cmd():
    """
    returns the mpirun command to be launched in a shell
    """
    try:
        config = get_config()
        config.compute_execution_info()
        cfgmpi = config.settings['MPI']
    except RuntimeError:
        cfgmpi = {}

    if cfgmpi != {}:
        cmd = get_mpi_cmd(cfgmpi)
    else:
        try:
            shcmd = "ompi_info -V -parsable 2>/dev/null"
            shout, _ = shell_cmd(shcmd)
            openmpi_series = int(re.sub(r'^.*Open MPI v([0-9]+).*$', r'\1',
                                 str(shout)))

            if openmpi_series == 1:
                cmd = "mpirun -np <ncsize> <exename>"
            elif openmpi_series == 4:
                cmd = "mpirun --mca btl ^openib " \
                      "--mca mca_component_show_load_errors 0 " \
                      "--use-hwthread-cpus --oversubscribe " \
                      "-np <ncsize> <exename>"
            else:
                cmd = "mpirun --oversubscribe " \
                      "-np <ncsize> <exename>"
        except ValueError:
            shcmd = "mpichversion -v"
            shout, return_code = shell_cmd(shcmd)
            if return_code != 0:
                cmd = "mpirun -n <ncsize> <exename>"
            else:
                # MPICH not detected, trying intelMPI
                cmd = "mpirun -n <ncsize> <exename>"

    return cmd
