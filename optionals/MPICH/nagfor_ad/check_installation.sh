#!/bin/bash
if [ -z "${COMPAD_MPI_CONFIG}" ] ; then echo "Error: COMPAD_MPI_CONFIG not set."; exit 1; fi
echo "Checking MPI installation :: $0"
echo "  COMPAD_MPI_IMPL   : ${COMPAD_MPI_IMPL}"
echo "  COMPAD_MPI_CONFIG : ${COMPAD_MPI_CONFIG}"
echo "  COMPAD_MPI_DIR    : ${COMPAD_MPI_DIR}"
MPITGT=`basename ${COMPAD_MPI_DIR}`
echo "  MPITGT            : ${MPITGT}"
if [ ! -d "${MPITGT}" ] ; then exit 2; fi
if [ ! -f "${MPITGT}/include/mpi.h" ] ; then exit 3; fi
if [ ! -f "${MPITGT}/include/mpi.mod" ] ; then exit 3; fi


exit 0
