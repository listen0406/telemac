#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Wed Apr  3 11:54:32 2024

@author: c87683
"""
import numpy as np

X = np.linspace(-np.pi/2,np.pi/2,1000)
Y = np.linspace(0,np.pi,1000)

file = open("./SquareBathy.xyz","w")

file.write("X\t\tY\t\tZ\n") #header

Pi = np.pi
for id_x, x in enumerate(X):
    for id_y, y in enumerate(Y):
        
        file.write(f"{x}\t{y}\t{-Pi}\n")

print("fichier écrit")
file.close()
