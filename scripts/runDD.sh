#!/bin/bash
#--nruns=10

verrou_dd_line --cache=clean /home/d69881/Documents/MYTEL/scripts/verrou_malp_rundd.sh /home/d69881/Documents/MYTEL/scripts/cmp_v.py | tee logex_DD_t2d_malpasset-nerd.cas

ls -1 | grep 'old' | xargs rm -f
