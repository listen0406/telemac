### TELEMAC settings -----------------------------------------------------------
export HOMETEL=/home/B61570/opentelemac/branches/rainbowfish
export PATH=/home/B61570/opentelemac/branches/rainbowfish/pytel:.:$PATH
### ALIASES -----------------------------------------------------------
export SOURCEFILE=/home/B61570/opentelemac/branches/rainbowfish/config/pysource.C7.nag5.sh
export SYSTELCFG=/home/B61570/opentelemac/branches/rainbowfish/config/systel.edf.cfg
export USETELCFG=C7.nag5
export RELTEL=v6p2
### COMPILERS -----------------------------------------------------------
### NAG  ---------------------------------------------------------
#REAL PATH : NAG=/logiciels/nagware/5.3
NAG=/logiciels/exploit
PATH=$NAG/bin:$PATH
LD_LIBRARY_PATH=$NAG/lib:$LD_LIBRARY_PATH
MANPATH=$NAG/man
export NAG PATH MANPATH
### MPI -----------------------------------------------------------
export PATH=/netdata/systel/LIBRARY//mpi/C7.nag5/bin:$PATH
export LD_LIBRARY_PATH=/netdata/systel/LIBRARY//mpi/C7.nag5/lib:$LD_LIBRARY_PATH
### EXTERNAL LIBRARIES -----------------------------------------------------------

### HDF5 -----------------------------------------------------------
HDF5HOME=/netdata/systel/LIBRARY//HDF5/HDF5-1.8.7_C7.nag5/
export HDF5HOME
LD_LIBRARY_PATH=$HDF5HOME/lib:$LD_LIBRARY_PATH
LD_RUN_PATH=$HDF5HOME/lib:$MEDHOME/lib:$LD_RUN_PATH
export LD_LIBRARY_PATH LD_RUN_PATH
### MED  -----------------------------------------------------------
MEDHOME=/netdata/systel/LIBRARY//MED/MED-3.0.5_C7.nag5/
export MEDHOME
LD_LIBRARY_PATH=$MEDHOME/lib:$LD_LIBRARY_PATH
export LD_LIBRARY_PATH
PATH=$MEDHOME/bin:$PATH
export PATH
### PARAVIEW  ---------------------------------------------------------
export PATH=/netdata/pvmeshl/PARAVIEW_SERAFIN/Paraview/Install/bin:$PATH
export PV_PLUGIN_PATH=/netdata/pvmeshl/PARAVIEW_SERAFIN/Paraview/Install/bin/plugins
