#!/bin/bash
#--nruns=10

verrou_dd_line --cache=continue --res-with-all-samples $HOMETEL/scripts/verrou_malp_rundd.sh $HOMETEL/scripts/cmp_v.py | tee logex_DD_t2d_malpasset-nerd.cas

ls -1 | grep 'old' | xargs rm -f
