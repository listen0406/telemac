#!/bin/bash
if [ -z "${COMPADII_MPI_CONFIG}" ] ; then echo "Error: COMPADII_MPI_CONFIG not set."; exit 1; fi
echo "Checking MPI installation :: $0"
echo "  COMPADII_MPI_IMPL   : ${COMPADII_MPI_IMPL}"
echo "  COMPADII_MPI_CONFIG : ${COMPADII_MPI_CONFIG}"
echo "  COMPADII_MPI_DIR    : ${COMPADII_MPI_DIR}"
MPITGT=`basename ${COMPADII_MPI_DIR}`
echo "  MPITGT            : ${MPITGT}"
if [ ! -d "${MPITGT}" ] ; then exit 2; fi
if [ ! -f "${MPITGT}/include/mpi.h" ] ; then exit 3; fi
if [ ! -f "${MPITGT}/lib/mpi.mod" ] ; then exit 4; fi


exit 0