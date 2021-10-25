#!/usr/bin/env python3
# -*- coding: utf-8 -*-

import numpy as np
from scipy.optimize import fsolve

def f(x, a):
    return - x - 1. + np.sqrt(a**2 + x**2) + \
        np.sqrt((1.-a)**2 + (a*x/(1.-a))**2)


nx = 100 # resolution
lx = 1.   # domain [0:1]
dx = lx/nx

eps = 0.36

alpha = np.linspace(dx, 1.-dx, nx-1) # 0-->nx-2
print("#1-H/L  2-x  3-l/L 4-B/L")
for i in range(0, nx-2):
    al = alpha[i]
    x = fsolve(f, x0=2., args=(al))
    be = 1. - 2.*eps*x
    BL   = 1. + al*(1.-be)/(1.-al) 
    print("%0.2f %0.4f %0.4f %0.4f" % (al, *x, *be, *BL))





