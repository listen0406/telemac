#!/usr/bin/python3
import sys
from os import path, environ
import re
from tabnanny import check
import numpy as np
from xml.dom.minidom import Document
from data_manip.extraction.telemac_file import TelemacFile

def check_value(rep1,rep2):
	# path_ref = path.join(environ['HOMETEL'], 'examples', 'telemac2d', 'malpasset_dd_dep', 'f2d_alter_malpasset-nerd_sans_verrou.slf')
	path_ref = path.join(rep1,'r2d_alter_malpasset-nerd.slf')
	res_ref = TelemacFile(path_ref)

	path_test = path.join(rep2,'r2d_alter_malpasset-nerd.slf')
	res_test = TelemacFile(path_test)

	nb_values_ref = res_ref.npoin2
	nb_values_test = res_test.npoin2
	print("nombre de  points  ref = {}".format(nb_values_ref))
	print("nombre de  points  test = {}".format(nb_values_test))
	if nb_values_ref != nb_values_test :
		print("Comparaison impossible Points : {} != {}".format(nb_values_ref,nb_values_test))
		return

	nb_times_ref = res_ref.times
	nb_times_test = res_test.times
	if nb_times_ref != nb_times_test :
		print("Comparaison impossible Times : {} != {}".format(nb_times_ref,nb_times_test))
		return

	status = True
	eps=[1.E2, 1.E2, 1.E-8, 1.E-8, 1.E-15]
	var_name = res_ref.varnames
	print("Number of records: ", res_test.ntimestep)
	print("Number of variables: ", res_test.nvar)
	# print("Variable names: ", res_test.varnames)
	# print("Variable units: ", res_test.varunits)
	print("Times for each record: ", res_test.times)
	print("Number of records: ", res_ref.ntimestep)
	print("Number of variables: ", res_ref.nvar)
	# print("Variable names: ", res_ref.varnames)
	# print("Variable units: ", res_ref.varunits)
	print("Times for each record: ", res_ref.times)
	for v in range(len(var_name)) :
		print("Grandeur : {}".format(var_name[v]))
		values_ref = res_ref.get_data_value(var_name[v], 0)
		values_test = res_test.get_data_value(var_name[v], 0)
		diff=0
		diff_max=0
		for i in range(len(values_ref)) :
			diff = abs(values_ref[i]-values_test[i])
			diff_max = max(diff_max,diff)
			# Qu'est-ce qu'il y a dans velocity[i]
			if(status == True and diff > eps[v]) :
				status = False
		print("Différence max pour {} : {} {}".format(var_name[v],diff_max,res_test.varunits[v]))
	
	res_ref.close()
	res_test.close()

	# print(status)
	if (status == True):
		print("TEST réussi")
		sys.exit(0) #succès
	else :
		print("TEST échoué")
		sys.exit(1) #echec
	# return status

# def cmpRep(rep1, rep2):
# 	print("Comparaison entre {} et {} :".format(rep1,rep2))
# 	status1=check_value(rep1)
# 	status2=check_value(rep2)
# 	if status1 != status2:
# 		sys.exit(1) #echec
# 	else:
# 		sys.exit(0) #succès

if __name__ == "__main__":
	# if len(sys.argv)==2: #pratique pour déboguer et pour les futurs outils de visu
	# 	print(check_value(sys.argv[1]))
	if len(sys.argv)==3:
		check_value(sys.argv[1], sys.argv[2])
