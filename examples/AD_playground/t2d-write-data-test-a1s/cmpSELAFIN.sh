#!/bin/bash
if [ $# -lt 2 ] ; then
    echo "Usage:  $0 file1 file2"
    exit
fi
if [ ! -f "$1" ] ; then
    echo "File '$1' not found."
    exit
fi
if [ ! -f "$2" ] ; then
    echo "File '$2' not found."
    exit
fi
ALL=$3
if [ "-A" == "${ALL}"  -o "-a" ==  "${ALL}" ] ; then
  diffSELAFIN.py  --scan --core $1 $2 | tee  cmpSELAFIN.log
else
  diffSELAFIN.py  --scan --core $1 $2 > cmpSELAFIN.log
  diffSELAFIN.py  --core $1 $2 
fi
sed -n '/First /,/Second /p' cmpSELAFIN.log  | sed '$d' > cmpSELAFIN1.log
sed -n '/Second /,/Header /p' cmpSELAFIN.log  | sed '$d' > cmpSELAFIN2.log
meld cmpSELAFIN1.log cmpSELAFIN2.log
