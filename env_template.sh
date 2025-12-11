# Example of a TELEMAC environment setup for Linux
# Sourcing it will position some environment variables that may be hepful to
# build and run TELEMAC.

# Path to TELEMAC root directory
export HOMETEL=$(cd $(dirname $BASH_SOURCE) && pwd)

# Add TELEMAC Python scripts to PATH and PYTHONPATH
export PATH=$HOMETEL/scripts/python3:$PATH
export PYTHONPATH=$HOMETEL/scripts/python3

# Force Python to flush its output
export PYTHONUNBUFFERED=1

# Optional user-installed dependencies
export MED_ROOT=$HOME/telemac-deps/med-4.1.0
export AED2_ROOT=$HOME/telemac-deps/libaed2-1.1.0
export GOTM_ROOT=$HOME/telemac-deps/gotm-5.3.0

# Add optional dependencies to LD_LIBRARY_PATH
export LD_LIBRARY_PATH=$MED_ROOT/lib:$AED2_ROOT/lib:$GOTM_ROOT/lib:$LD_LIBRARY_PATH
