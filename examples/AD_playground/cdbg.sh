#!/bin/bash
MODE=$1
CONF=$2
CAS=$3
echo "Mode  : ${MODE}"
echo "CONF  : ${CONF}"
echo "CASe  : ${CAS}"
if [ ! -f "${CAS}" ] ; then
    echo "Usage :  $0 CONF CAS"
    exit 1
fi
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
rm -rf ${WDIR}
rm -f ${GEXE}
