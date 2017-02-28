#!/bin/bash
MODE=nf_t1s
FF=tp0
rm -f t2d_flushing_v01_t1s ; telemac2d.py -f $CFG -w RRR -c ${MODE} -t t2d_flushing_v01_t1s.cas | tee ${FF}.log; mv r2d_flushing_v01_t1s.slf ${FF}.slf; scan.py --core ${FF}.slf > ${FF}.dat
#
#
MODE="nf_openmpi_t1s  --ncsize=1"
FF=tp1
rm -f t2d_flushing_v01_t1s ; telemac2d.py -f $CFG -w RRR -c ${MODE} -t t2d_flushing_v01_t1s.cas | tee ${FF}.log; mv r2d_flushing_v01_t1s.slf ${FF}.slf; scan.py --core ${FF}.slf > ${FF}.dat
#
#
MODE="nf_openmpi_t1s  --ncsize=2"
FF=tp2
rm -f t2d_flushing_v01_t1s ; telemac2d.py -f $CFG -w RRR -c ${MODE} -t t2d_flushing_v01_t1s.cas | tee ${FF}.log; mv r2d_flushing_v01_t1s.slf ${FF}.slf; scan.py --core ${FF}.slf > ${FF}.dat
#
#
MODE="nf_openmpi_t1s  --ncsize=3"
FF=tp3
rm -f t2d_flushing_v01_t1s ; telemac2d.py -f $CFG -w RRR -c ${MODE} -t t2d_flushing_v01_t1s.cas | tee ${FF}.log; mv r2d_flushing_v01_t1s.slf ${FF}.slf; scan.py --core ${FF}.slf > ${FF}.dat
#
#
MODE="nf_openmpi_t1s  --ncsize=4"
FF=tp4
rm -f t2d_flushing_v01_t1s ; telemac2d.py -f $CFG -w RRR -c ${MODE} -t t2d_flushing_v01_t1s.cas | tee ${FF}.log; mv r2d_flushing_v01_t1s.slf ${FF}.slf; scan.py --core ${FF}.slf > ${FF}.dat
