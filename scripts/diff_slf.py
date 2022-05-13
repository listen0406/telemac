#!/usr/bin/python3
import sys
from os import path, environ
import re
from tabnanny import check
import numpy as np
from xml.dom.minidom import Document
from data_manip.extraction.telemac_file import TelemacFile

def check_value(file1,file2):
	res_1 = TelemacFile(file1)

	res_2 = TelemacFile(file2)

	nb_values_1 = res_1.npoin2
	nb_values_2 = res_2.npoin2
	print("nombre de  points  1 = {}".format(nb_values_1))
	print("nombre de  points  2 = {}".format(nb_values_2))
	if nb_values_1 != nb_values_2 :
		print("Comparaison impossible Points : {} != {}".format(nb_values_1,nb_values_2))
		return

	nb_times_1 = res_1.times
	nb_times_2 = res_2.times
	if nb_times_1 != nb_times_2 :
		print("Comparaison impossible Times : {} != {}".format(nb_times_1,nb_times_2))
		return
    

	status = True
	eps=[1.E2, 1.E2, 1.E-8, 1.E-8, 1.E-15]
	var_name = res_1.varnames
	print("Number of records: ", res_2.ntimestep)
	print("Number of variables: ", res_2.nvar)
	# print("Variable names: ", res_2.varnames)
	# print("Variable units: ", res_2.varunits)
	print("Times for each record: ", res_2.times)
	print("Number of records: ", res_1.ntimestep)
	print("Number of variables: ", res_1.nvar)
	# print("Variable names: ", res_1.varnames)
	# print("Variable units: ", res_1.varunits)
	print("Times for each record: ", res_1.times)
	for v in range(len(var_name)) :
		print("Grandeur : {}".format(var_name[v]))
		values_1 = res_1.get_data_value(var_name[v], 0)
		values_2 = res_2.get_data_value(var_name[v], 0)
		diff=0
		diff_max=0
		for i in range(len(values_1)) :
			diff = abs(values_1[i]-values_2[i])
			diff_max = max(diff_max,diff)
			# Qu'est-ce qu'il y a dans velocity[i]
			if(status == True and diff > eps[v]) :
				status = False
		print("Différence max pour {} : {} {}".format(var_name[v],diff,res_2.varunits[v]))
	
	res_1.close()
	res_2.close()
	if (status == True):
		print("TEST réussi")
		sys.exit(0) #succès
	else :
		print("TEST échoué")
		sys.exit(1) #echec

if __name__ == "__main__":
	# if len(sys.argv)==2: #pratique pour déboguer et pour les futurs outils de visu
	# 	print(check_value(sys.argv[1]))
	if len(sys.argv)==3:
		check_value(sys.argv[1], sys.argv[2])
