#!/bin/bash

DIR="$1"
telemac2d.py -w DD_t2d_malpasset-nerd.cas --ncsize 1 t2d_malpasset-nerd.cas > ${DIR}/log_verroudd.txt

#Pour malpasset
mv $HOMETEL/examples/telemac2d/malpasset_dd_new_comp_full/r2d_malpasset-nerd.slf $DIR/r2d_malpasset-nerd.slf
# mv $DIR/r2d_malpasset-nerd.slf $DIR/r2d_alter_malpasset-nerd.slf
# run_telfile.py alter -f -1 $DIR/r2d_malpasset-nerd.slf $DIR/r2d_alter_malpasset-nerd.slf
# rm $DIR/r2d_malpasset-nerd.slf