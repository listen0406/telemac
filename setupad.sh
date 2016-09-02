#!/bin/bash
source setup.sh
export CFG=configs/systel.nagfor_ad.cfg
sed -i "s;\(^[ \t]*root[:=]\).*$;\1${PWD};" $CFG

