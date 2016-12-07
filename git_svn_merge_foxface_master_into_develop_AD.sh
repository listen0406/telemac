#!/bin/bash
BRANCH=develop_AD

KEEP=`git diff --name-only  master | grep -v configs/systel.nagfor_ad.cfg`

echo -e "FILES TO KEEP ::\n${KEEP}"

git checkout ${BRANCH} 
RES=$?
echo "RES :: ${RES}"
if [ "${RES}" != "0" ] ; then
    echo "ERROR during checkout of develop_AD"
    exit 2
fi

N=SAVE00__00
mkdir ${N}
for F in ${KEEP} ; do
    for i in ${F} ; do
	D=`dirname $i`
	mkdir -p ${N}/${D}
	echo " ${i}   ---->  ${N}/${D} "
	cp ${i} ${N}/${D}
    done
done

read -p " Merge foxface master into develop_AD ??? [YES/N] ?? : " ANS
if [ "${ANS}" != "YES" ] ; then
    rm -rf ${N}
    echo " aborted ... "
    exit 3
fi

git merge --no-commit master

for F in `find ${N} -type f ` ; do
    for i in ${F} ; do
	NF=`echo ${F} | sed "s;${N}/;;"`
	echo " ${F}   -->  ${NF} "
	D=`dirname ${NF}`
	mkdir -p ${D}
 	cp ${F} ${NF}
        git add ${NF}
    done
done
rm -rf ${N}


echo "  Done."
echo "  Now run"
echo "      git commit         :  commit changes from master"
echo "      git citool         :  inspect and commit changes from master"
echo "      git merge --abort  :  to revert branch ${BRANCH} "

