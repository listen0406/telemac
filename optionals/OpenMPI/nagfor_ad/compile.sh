#!/bin/bash
COMPAD_CC=gcc
COMPAD_CXX=g++
echo "`basename ${PWD}` : Compiling extra lib `basename ${PWD}`:"
if [ -z "${COMPAD_CC}" ] ; then
    echo "`basename ${PWD}` : Variable COMPAD_CC not set. Cannot compile."
elif [ -z "${COMPAD_CXX}" ] ; then
    echo "`basename ${PWD}` : Variable COMPAD_CXX not set. Cannot compile."
else
    make -f Makefile.COMPAD COMPAD_CC=${COMPAD_CC} COMPAD_CXX=${COMPAD_CXX} check_and_build

fi