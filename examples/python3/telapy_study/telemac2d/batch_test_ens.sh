#!/bin/bash
#SBATCH --job-name=t2d_ens
#SBATCH -N 13
#SBATCH --ntasks-per-node 24
#SBATCH -p prod
#SBATCH --mem=16gb                    # Job memory request
#SBATCH --time=02:00:00               # Time limit hrs:min:sec
#SBATCH -o ens100.out


cd $HOMETEL/examples/python3/telapy_study/telemac2d
time mpirun --mca btl ^openib --mca mca_component_show_load_errors 0 --mca mpi_warn_on_fork 0  --bind-to core --map-by core -np ${SLURM_NTASKS} python ./test_ens.py
