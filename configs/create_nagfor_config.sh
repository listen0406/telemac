#!/bin/bash
SRC=systel.nagfor_ad_dvlp.cfg
TGT=systel.nagfor_ad.cfg

cp ${SRC} ${TGT}

function clean() {
    MSK="$1"
    sed -i "/__\/[ \t]* ${MSK}/,/####[ \t]*JRSNIP/d" ${TGT}
    sed -i "s/[ \t]*${MSK}[a-zA-Z_]*//g" ${TGT}
    
}
clean "nf_t1v_"
clean "nf_t1v1_"
clean "nf_t1v5_dbg_"

sed -i '/JRSNIP/d;s/_dvlp//g' ${TGT}

diffuse ${SRC} ${TGT}
