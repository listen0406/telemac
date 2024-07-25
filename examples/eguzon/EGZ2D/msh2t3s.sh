#!/bin/bash

# vérifier l'existance du fichier de données $1
if [ $1 == '' ] || [ ! -f $1 ]; then
    echo "Can not find the input file !"
    exit
fi

    MSH_FILE=$1 # input msh file
    #T3S_FILE=${MSH_FILE%.*}".t3s"
    
#header
#    cat template.t3s > $T3S_FILE
echo '#########################################################################'
echo ':FileType t3s  ASCII  EnSim 1.0'
echo '# Canadian Hydraulics Centre/National Research Council (c) 1998-2012'
echo '# DataType                 2D T3 Scalar Mesh'
echo '#'
echo ':Application              BlueKenue'
echo ':Version                  3.3.4'
echo ':WrittenBy                '$USER
echo ':CreationDate             echo '$(date '+%Y-%m-%d')
echo '#'
echo '#------------------------------------------------------------------------
#'
echo ':AttributeName 1 NodeType'
echo ':AttributeType 1 oneof  "Interior=0" "OutLine=1" "SubMesh=2" "HardPoint=3" "HardLine=4" "HardIsland=5" "SoftLine=6" "SoftIsland=7"'

#data
    N_BEGIN=$(grep -nr '$Nodes' $MSH_FILE | awk -F":" '{print $1}')
    NPOINT=$(awk -v nbegin="$N_BEGIN" 'NR==nbegin+1 {print $1}' $MSH_FILE)
    E_BEGIN=$(grep -nr '$Elements' $MSH_FILE | awk -F":" '{print $1}')
    E_END=$(grep -nr '$EndElements' $MSH_FILE | awk -F":" '{print $1}')
    
#read
awk -v nbegin="$N_BEGIN" -v npoint="$NPOINT" -v ebegin="$E_BEGIN" \
	-v eend="$E_END" 'BEGIN{i=0;nelem=0} \
	NR>nbegin+1 && i<npoint {i++; x[i]=$2; y[i]=$3;next} \
	NR>ebegin+1 && NR<eend { \
	if($2==2){nelem++;v1[nelem]=$6;v2[nelem]=$7;v3[nelem]=$8;next}} \
	END{ \
	print "#";
	print ":NodeCount "npoint;
	print ":ElementCount "nelem;
	print ":ElementType  T3"
	print "#";
	print ":EndHeader";
	for(i=1;i<=npoint;i++) {print x[i],y[i],0};
	for(i=1;i<=nelem;i++) { \
	AB1=x[v2[i]]-x[v1[i]]; AB2=y[v2[i]]-y[v1[i]]; \
	AC1=x[v3[i]]-x[v1[i]]; AC2=y[v3[i]]-y[v1[i]]; \
	if(AB1*AC2 - AB2*AC1 > 0.0) {print v1[i],v2[i],v3[i]} \
	else {print v1[i],v3[i],v2[i]}}	
	}' $MSH_FILE #>> $T3S_FILE



