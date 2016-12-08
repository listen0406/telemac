#!/bin/bash
if [ $# != 2 ] ; then
    echo "Usage:  $0 OLDBLDDIR NEWBLDDIR"
    exit
fi
SRC=$1
TGT=$2
echo "start moving"
if [ ! -d "$SRC" ] ; then
    echo "Error: source \"${SRC}\" does not exist."
    exit
fi
if [ -d "$TGT" ] ; then
    echo "Error: target \"${TGT}\" exist."
    exit
fi
cp -r ${SRC} ${TGT}
#find . -name "*.cmd*" -exec sed -n 's;/lib;_dvlp/lib;gp' {} \;
find ${TGT} -name "*.cmd*" -exec sed -i "s;${SRC}/lib;${TGT}/lib;g" {} \;
