# coding: utf-8
"""
Tools for driven studies parallel run and cmd executions
========================================================
"""
import os
import re
import shlex
import subprocess

from configuration.cfg import get_config
from execution.get import get_mpi_cmd, get_hpc_cmd, get_hpc_depend


def run_shell_cmd(cmd, msg='', filename=''):
    """
    execute the command cmd, trapping the possible errors
    standard output and error from cmd displayed in realtime
    """
    abort = False
    p = subprocess.Popen(shlex.split(cmd))

    p.wait()
    return p.returncode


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


def hpc_cmd():
    """
    returns the batch command and job skeleton
    """
    try:
        config=get_config()
        config.compute_execution_info()
        cfghpc = config.settings['HPC']
    except Exception:
        cfghpc = {}

    if cfghpc != {}:
        cmd = get_hpc_cmd(config.settings['HPC'])
        jobfile = config.settings['HPC']['STDIN'][0]
        stdin = config.settings['HPC']['STDIN'][1]
    else:
        raise Exception("ERROR: hpc section not found in config file")
    return cmd, jobfile, stdin


def hpc_dep():
    """
    returns the batch dependency option
    """
    try:
        config=get_config()
        config.compute_execution_info()
        cfghpc = config.settings['HPC']
    except Exception:
        cfghpc = {}

    if cfghpc != {}:
        dep = get_hpc_depend(config.settings['HPC'])
    else:
        raise Exception("ERROR: hpc section not found in config file")
    if dep == '':
        return None
    else:
        return dep


# Global error handler
def global_except_hook(exctype, value, traceback):
    """
    Shut down a whole MPI application if one of the processes fails
    """
    import sys
    try:
        import mpi4py.MPI
        sys.stderr.write("\n*****************************************************\n" +
                         "Uncaught exception was detected on rank {}. \n".format(
                             mpi4py.MPI.COMM_WORLD.Get_rank()))
        from traceback import print_exception
        print_exception(exctype, value, traceback)
        sys.stderr.flush()
    finally:
        try:
            import mpi4py.MPI
            mpi4py.MPI.COMM_WORLD.Abort(1)
        except Exception as e:
            sys.stderr.write("*****************************************************\n")
            sys.stderr.write("Sorry, we failed to stop MPI, this process will hang.\n")
            sys.stderr.write("*****************************************************\n")
            sys.stderr.flush()
            raise e
