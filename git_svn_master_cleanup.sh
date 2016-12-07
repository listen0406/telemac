#!/bin/bash
RUN="      configs/create_nagfor_config.sh \
"
CLUP="builds/cp_build_dir.sh \
      builds/mv_build_dir.sh \
      sources/bief_deep_copy* \
      sources/ren*.sh \
      configs/create_nagfor_config.sh \
      configs/systel.nagfor_ad_dvlp.cfg \
      git_svn_merge_develop_AD_*.sh \
"

for F in ${RUN} ; do
    D=`dirname $F`
    PPWD=${PWD}
    cd ${D}
    bash ./`basename ${F}`
    cd ${PPWD}
done

for F in ${CLUP} ; do
    git rm -f ${F}
done
