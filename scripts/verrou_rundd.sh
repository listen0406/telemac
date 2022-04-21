#!/bin/bash
#CPU=1 par défaut pour changer: "export CPU=value"
DIR="$1"
telemac2d.py -w outDD_t2d_thacker2-eria.cas --ncsize 1 t2d_thacker2-eria.cas > ${DIR}/log_verroudd.txt

#Pour malpasset
mv $HOMETEL/examples/telemac2d/malpasset_dd/r2d_malpasset-nerd.slf $DIR/
run_telfile.py alter -d -1 $DIR/r2d_malpasset-nerd.slf $DIR/r2d_last_malpasset-nerd.slf