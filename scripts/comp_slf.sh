#!/bin/bash
FILE_1="$1"
FILE_2="$2"

mkdir -p comp_${FILE_1}\|${FILE_2}
python3 /home/d69881/Documents/MYTEL/scripts/diff_slf.py ${FILE_1} ${FILE_2} > comp_${FILE_1}\|${FILE_2}/comp.txt
