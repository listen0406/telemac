#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Tue Jul  9 17:50:53 2024

@author: c87683
"""

filename = "/home/c87683/git-eguzon/examples/eguzon/EGZ/Eguzon_Bathy.xyz"
newfilename = "/home/c87683/git-eguzon/examples/eguzon/EGZ/Eguzon_Bathy_Reverse.xyz"

file = open(filename,'r')
newfile = open(newfilename,'w')

# on lit ligne par ligne
line = file.readline()
print(line)

# On recopie le header
newfile.write(line)


while True:
    
    line = file.readline()
    if not line:
        break
    
    line = line.split()
    x = float(line[0])
    y = float(line[1])
    v = float(line[2])
    newfile.write(f"{x}\t{y}\t{-v}\n")
    
print("fichier écrit")