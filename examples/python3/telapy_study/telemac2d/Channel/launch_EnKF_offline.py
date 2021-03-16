#!/usr/bin/env python3
"""
This script is used to run N simulations of Telemac2d code.
"""
import os
from argparse import ArgumentParser, RawDescriptionHelpFormatter

from telapy.tools.driven_utils import run_shell_cmd, mpirun_cmd, hpc_cmd
from utils.files import put_file_content

parser = ArgumentParser(
    formatter_class=RawDescriptionHelpFormatter,
    description=('''\n\
    Run a telemac2d Enkf test.
    '''))
parser.add_argument(
    "-N", "--nodes", dest="hpc_nodes",
    default=None,
    help="Number of nodes for batch submission. If missing run is interactive")
parser.add_argument(
    "-np", "--nproc",
    default=None,
    help="Number of processors for interactive execution. Default is number of physical cores")
parser.add_argument(
    "-ppn", "--ntasks-per-node", dest="hpc_ppn",
    default=None,
    help="Number of processes per node. Default is system dependent. Usually all PU's")
parser.add_argument(
    "-p", "--partition", dest="hpc_queue",
    default=None,
    help="Submission partition")
parser.add_argument(
    "-wt", "--time", dest="hpc_walltime",
    default=None, type=str,
    help="Limit on walltime")
parser.add_argument(
    "-J", "--job-name", dest="hpc_job",
    default="test_Enkf_off",
    help="Job name")
parser.add_argument(
    "-o", "--output", dest="hpc_out",
    default=None,
    help="Output file")
parser.add_argument(
    "-d", "--depend", dest="depend",
    default=None,
    help="Launch after job xxx completes")
parser.add_argument(
    "-fw", "--first_win", dest="first_win",
    default=0,
    help="First assimilation win counter")
parser.add_argument(
    "-lw", "--last_win", dest="last_win",
    default=0,
    help="Last assimilation win counter")
opt = parser.parse_args()

workdir = os.path.join(os.path.expandvars('$HOMETEL'),
                       'examples', 'python3', 'telapy_study', 'telemac2d', 'Channel',)

os.chdir(workdir)

filename = os.path.join(os.path.expandvars('$HOMETEL'),
                        'examples', 'python3', 'telapy_study', 'telemac2d', 'Channel',
                        'run_EnKF_Channel_offline.py {} {}'.format(opt.first_win, opt.last_win))
mpicmd = mpirun_cmd()

try:
    from cpu_cores import CPUCoresCounter

    instance = CPUCoresCounter.factory()
    ncores = instance.get_physical_cores_count()
except Exception:
    ncores = os.cpu_count()

if not opt.hpc_nodes:
    if opt.nproc:
        nproc = opt.nproc
    else:
        nproc = ncores

    cmd = mpicmd.replace('<ncsize>', str(nproc))
    cmd = cmd.replace('<exename>', filename)

    print('Running in ', os.getcwd())
    print('Launching ', cmd)
    return_code = run_shell_cmd(cmd)
    if return_code != 0:
        raise Exception("\nERROR IN PARALLEL RUN.\n"
                        "THE COMMAND IS : {} \n"
                        " PROGRAM STOP.\n".format(cmd))

else:
    if opt.nproc:
        print('ERROR: -N (--nodes) and -np (--nproc) cannot be both present')
        exit()

    if not opt.hpc_out:
        opt.hpc_out = os.path.splitext(opt.hpc_job)[0] + '.out'

    cmds, jobfile, stdin = hpc_cmd()

    stdin = stdin.replace('\n ', '\n')
    stdls = stdin.split('\n')
    for pos, li in enumerate(stdls):
        if '<queue>' in li:
            if opt.hpc_queue:
                stdls[pos] = li.replace('<queue>', opt.hpc_queue)
            else:
                stdls[pos] = ''
        if '<walltime>' in li:
            if opt.hpc_walltime:
                stdls[pos] = li.replace('<walltime>', opt.hpc_walltime)
            else:
                stdls[pos] = ''
        if '<jobid>' in li:
            if opt.depend:
                stdls[pos] = li.replace('<jobid>', opt.depend)
            else:
                stdls[pos] = ''
        if '<nctile>' in li:
            if opt.hpc_ppn:
                stdls[pos] = li.replace('<nctile>', opt.hpc_ppn)
            else:
                stdls[pos] = li.replace('<nctile>', str(ncores))
        if '<ncnode>' in li:
            stdls[pos] = li.replace('<ncnode>', opt.hpc_nodes)
            if '#SBATCH' in li:
                nproc = '${SLURM_NTASKS}'
            if '#PBS' in li:
                nproc = '${PBS_NP}'
        if '<jobname>' in li:
            stdls[pos] = li.replace('<jobname>', opt.hpc_job)
        if '<sortiefile>' in li:
            stdls[pos] = li.replace('<sortiefile>', opt.hpc_out)
        if '<errname>' in li:
            stdls[pos] = li.replace('<errname>', os.path.splitext(opt.hpc_out)[0] + '.err')

    stdls = [x for x in stdls if x != '']
    stdin = '\n'.join(stdls)
    stdin = stdin.replace('<workdir>', workdir)
    stdin = stdin.replace('<mpi_cmdexec>', mpicmd)
    stdin = stdin.replace('<exename>', filename)
    stdin = stdin.replace('<ncsize>', nproc)

    put_file_content(jobfile, stdin.split('\n'))
    print('Running in ', os.getcwd())
    for cmd in cmds.split(';'):
        print('Launching ', cmd)
        run_shell_cmd(cmd)
