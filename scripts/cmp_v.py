#!/usr/bin/python3
import sys
from os import path, environ
import re
import numpy as np
from xml.dom.minidom import Document
from data_manip.extraction.telemac_file import TelemacFile
from utils.exceptions import TelemacException



def cmpRep(rep1, rep2):
	#Fichier à comparer
	cmp_file='r2d_malpasset-nerd.slf'



	# path_ref = "/home/d69881/Documents/MYTEL/examples/telemac2d/malpasset_dd_new/dd.line/ref/r2d_malpasset-nerd.slf"
	path_ref = path.join(rep1,cmp_file)
	res_ref = TelemacFile(path_ref)
	
	# path_test = "/home/d69881/Documents/MYTEL/examples/telemac2d/malpasset_dd_new/dd.line/ref/r2d_malpasset-nerd.slf"
	path_test = path.join(rep2,cmp_file)
	res_test = TelemacFile(path_test)

	print(res_ref.get_data_value)
	print(path_test)

	#Vérifier si les 2 fichiers sont bien comparables
	# if res_ref._values.shape != res_test._values.shape:
	# 	raise TelemacException(
    #             "Different shape between files (ntimestep, nvar, npoin):\n"
    #             "{}: {}\n{}: {}"
    #             .format(path_ref, res_ref._values.shape,
    #                     path_test, res_test._values.shape))

	#Si on ne modifie pas cette valeur alors la comparaison est vraie
	status = True
	
	#Ecart acceptable
	eps=[1.E-8, 1.E-8, 1.E-8, 1.E-8, 1.E-15]

	var_name = res_ref.varnames
	print("Number of records ref: ", res_ref.ntimestep)
	print("Number of records test: ", res_test.ntimestep)
	print("Times for each record ref: ", res_ref.times)
	print("Times for each record test: ", res_test.times)

	print("Number of variables ref: ", res_ref.nvar)
	print("Number of variables test: ", res_test.nvar)
	# print("Variable names: ", res_ref.varnames)
	# print("Variable names: ", res_test.varnames)
	# print("Variable units: ", res_ref.varunits)
	# print("Variable units: ", res_test.varunits)

	for v in range(len(var_name)) :
		print("Champ : {}".format(var_name[v]))
		#Récupération des données du champ au dernier pas de temps (avec le '-1')
		values_ref = res_ref.get_data_value(var_name[v], -1)
		values_test = res_test.get_data_value(var_name[v], -1)

		diff =0
		diff_max = 0
		num_gr = 0
		for i in range(len(values_ref)) :
			diff =abs(values_ref[i]-values_test[i])
			diff_max = max(diff_max,diff)
			if(diff > eps[v]) :	
				num_gr += 1
			if(status == True and diff > eps[v]) :
				#On peut sys.exit(1) ici mais cela enlève certaines informations
				status = False
		print("Différence max pour {} : {} {}".format(var_name[v],diff_max,res_test.varunits[v]))
		print("Nombre de points avec une différence supérieur à {} : {}".format(eps[v],num_gr))

	res_ref.close()
	res_test.close()

	if not(status):
		print("Echec : L'écart entre les fichiers est trop grand")
		sys.exit(1) #echec
	else:
		print("Succès : L'écart entre les fichiers est acceptable")
		sys.exit(0) #succès

if __name__ == "__main__":
	if len(sys.argv)==3:
		cmpRep(sys.argv[1], sys.argv[2])

