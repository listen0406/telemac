#!/bin/bash
SRC=systel.nagfor_ad_dvlp.cfg
TGT=systel.nagfor_ad.cfg

cp ${SRC} ${TGT}
sed -i '/JRSNIP/d;s/_dvlp//g' ${TGT}

diffuse ${SRC} ${TGT}
