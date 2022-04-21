#!/bin/bash
#CPU=1 par défaut pour changer: "export CPU=value"
#MODE_TEL="1" pour verrou par défaut/ "export MODE_TEL="0" pour gdb / "2" pour sans verrou"
#--vr-seed=276876
FILE="$1"
ROUNDING="$2"


mkdir -p ${FILE}_${ROUNDING}

export PARAM="--tool=verrou --rounding-mode=$ROUNDING --vr-verbose=yes --exclude=<root>/lib.ex --exit-on-first-error=yes <exename>"

if [ ${MODE_TEL} = "0" ]
then
#Execution de telemac avec verrou et gdb
	echo "Mode d'arrondi : ${ROUNDING}"
	echo 'GDB activé'
	export USETELCFG=S10.gfortran.verrou.debug
	sed -i "s#^mpi_cmdexec: mpiexec -np <ncsize> valgrind --vgdb=full --vgdb-error=0.*#mpi_cmdexec: mpiexec -np <ncsize> valgrind --vgdb=full --vgdb-error=0 $PARAM#g" /home/d69881/Documents/MYTEL/configs/systel.edf.cfg
	telemac2d.py -w ${FILE}_${ROUNDING} --ncsize $CPU $FILE > ${FILE}_${ROUNDING}/log_gdb_${ROUNDING}_${CPU}.txt
elif [ ${MODE_TEL} = "2" ]
then
#Execution normal de telemac
	echo "Exécution sans verrou"
	export USETELCFG=S10.gfortran.dyn
	mkdir -p ${FILE}_sans_verrou
	telemac2d.py -w ${FILE}_sans_verrou --ncsize $CPU $FILE > ${FILE}_sans_verrou/log_sans_verrou_${CPU}.txt
else
#Execution de telemac avec verrou
	echo "Mode d'arrondi : ${ROUNDING}"
	export USETELCFG=S10.gfortran.verrou
	sed -i "s#^mpi_cmdexec: mpiexec -np <ncsize> valgrind --tool=verrou.*#mpi_cmdexec: mpiexec -np <ncsize> valgrind $PARAM#g" /home/d69881/Documents/MYTEL/configs/systel.edf.cfg	
	telemac2d.py -w ${FILE}_${ROUNDING} --ncsize $CPU $FILE > ${FILE}_${ROUNDING}/log_verrou_${ROUNDING}_${CPU}.txt
fi

#Suppresion des anciens fichiers
ls -1 | grep 'old' | xargs rm -f
