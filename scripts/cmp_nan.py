#!/usr/bin/python3
import sys
import os

def check_string(rep):
	temp_f=open(os.path.join(rep,"log_verroudd.txt"))
	datafile = temp_f.readlines()
	for line in datafile:
		if '+/-Inf' in line:
			return False # The string is found
		elif 'NaN' in line:
			return False # The string is found
	return True

def cmpRep(rep1, rep2):
	value1=check_string(rep1)
	value2=check_string(rep2)

	if value1 != value2:
		sys.exit(1) #echec
	else:
		sys.exit(0) #succès

if __name__ == "__main__":
	if len(sys.argv)==2: #pratique pour déboguer et pour les futurs outils de visu
		print(check_string(sys.argv[1]))
	if len(sys.argv)==3:
		cmpRep(sys.argv[1], sys.argv[2])
