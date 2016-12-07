#!/bin/bash
CONF=$1
CAS=$2
if [ ! -f "${CAS}" ] ; then
    echo "Usage :  $0 CONF CAS"
    exit 1
fi
MODE=telemac2d.py
LOGF=cgdb.log
echo "Runnign ${MODE}"
${MODE} -f $CFG -c ${CONF} -t ${CAS} 2>&1 >  ${LOGF}
WDIR=`sed -n '/copying.*t2dfort.f/{s,/t2dfort.f.*$,,;s,.*/,,;p}' ${LOGF}`
echo "WDIR :: ${WDIR}"
cd ${WDIR}
EXE=`find . -executable | grep out_`
echo "EXE  :: ${EXE}"
GEXE=`echo ${EXE} | sed 's;\./out_;;'`
echo "GEXE :: ${GEXE}"
cgdb ${EXE}
cd ..
#rm -rf ${WDIR}
rm -f ${GEXE}
