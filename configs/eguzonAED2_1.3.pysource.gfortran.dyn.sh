###
### TELEMAC settings ----------------------------------------------------------
###
# Path to Telemac root dir
export HOMETEL=$(dirname $(cd $(dirname $BASH_SOURCE) && pwd))
# Add Telemac Python scripts to PATH
export PATH=$HOMETEL/scripts/python3:$PATH
# Configuration file
export SYSTELCFG=$HOMETEL/configs/eguzonAED2_1.3.systel.cfg
# Name of the configuration to use
#export USETELCFG=S11.gfortran.dyn
export USETELCFG=eguzon.gfortran.dyn
# Path to this file
export SOURCEFILE=$HOMETEL/configs/eguzonAED2_1.3.pysource.gfortran.dyn.sh
### Python
# Force Python to flush its output
export PYTHONUNBUFFERED='true'
### API
export PYTHONPATH=$HOMETEL/scripts/python3:$PYTHONPATH
export LD_LIBRARY_PATH=$HOMETEL/builds/$USETELCFG/lib:$LD_LIBRARY_PATH
export LD_LIBRARY_PATH=$HOMETEL/builds/$USETELCFG/wrap_api/lib:$LD_LIBRARY_PATH
export PYTHONPATH=$HOMETEL/builds/$USETELCFG/wrap_api/lib:$PYTHONPATH

###
### COMPILER ------------------------------------------------------------------
###
ARCH=S11
COMP=gnu-10.2.1
# EXTERNAL=/data/rd/work/projets.002/systel.002/LIBRARY
EXTERNAL=$HOME/opt2
export OMP_NUM_THREADS=1
export OMPI_MCA_hwloc_base_binding_policy=none
export F90=gfortran
###
### EXTERNAL LIBRARIES --------------------------------------------------------
###
### MED  ------------------------------------------------------------
export MEDHOME=$EXTERNAL/med-4.1.1/arch/$ARCH
export LD_LIBRARY_PATH=$MEDHOME/lib:$LD_LIBRARY_PATH
export PATH=$MEDHOME/bin:$PATH
### METIS -----------------------------------------------------------
export METISHOME=$EXTERNAL/metis-5.1.0/arch/$ARCH
export LD_LIBRARY_PATH=$METISHOME/lib:$LD_LIBRARY_PATH
### ScaLAPACK -------------------------------------------------------
export SCALAPACKHOME=$EXTERNAL/scalapack-2.1.0/arch/$ARCH/$COMP
export LD_LIBRARY_PATH=$SCALAPACKHOME/lib:$LD_LIBRARY_PATH
### MUMPS -----------------------------------------------------------
export MUMPSHOME=$EXTERNAL/mumps-5.2.1/arch/$ARCH/$COMP
export LD_LIBRARY_PATH=$MUMPSHOME/lib:$LD_LIBRARY_PATH
### AED -------------------------------------------------------------
export AEDHOME=$HOMETEL/optionals/libaed2
export LD_LIBRARY_PATH=$AEDHOME/lib:$LD_LIBRARY_PATH
### GOTM -----------------------------------------------------------
export GOTMHOME=$EXTERNAL/gotm-2019-06-14-edf/arch/$ARCH/$COMP
export LD_LIBRARY_PATH=$GOTMHOME/lib:$LD_LIBRARY_PATH
### Python ---------------------------------------------------------
export PATH=$EXTERNAL/python-3.9.17/arch/$ARCH/$COMP/bin:$PATH
### Nexus mirror for PyPI
export PIP_INDEX_URL=https://nexus.retd.edf.fr/repository/pypi-all/simple
export PIP_INDEX=https://nexus.retd.edf.fr/repository/pypi-all/pypi
export PIP_TRUSTED_HOST=nexus.retd.edf.fr
