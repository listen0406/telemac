#!/bin/bash

awk 'BEGIN{len = 30.; L = 0.2; Y = 0.072; s = 0.00427; # canal rectangulaire
	  nx = 121; dx = len/(nx-1.); # resulution
          a = 0.4; b = 0.2368; c = 1.5088; 
	  #a = 0.6; b = 0.7528; c = 1.3707;
	   x1 = -0.5*(c-1.); y1 = 1.; x6 = x1 + c; y6 = y1; 
           x2 = x1 + 0.5*(c-1.); y2 = a; x5 = x2 + 1.; y5 = y2;
           x3 = x2 + 0.5*(1.-b); y3 = 0.; x4 = x3 + b; y4 = y3; 
           for(i=1; i <= nx; i++) {
              x = (i-1)*dx; zref = 0. - s*x;  
              printf("Profil Bief_1 Profil_%d %f\n", i, x);
              printf("%f %f B\n", (2*x1 - x2)*L, zref + (2*y1 - y2)*Y);  # P0
              printf("%f %f B\n", x1*L, zref + y1*Y);  # P1
              printf("%f %f B\n", x2*L, zref + y2*Y);  # P2
              printf("%f %f B\n", x3*L, zref + y3*Y);  # P3
	      #printf("%f %f B\n", 0.5*(x3+x4)*L, zref + 0.5*(y3+y4)*Y);  # P34
	      printf("%f %f B\n", x4*L, zref + y4*Y);  # P4
              printf("%f %f B\n", x5*L, zref + y5*Y);  # P5
              printf("%f %f B\n", x6*L, zref + y6*Y);  # P6
              printf("%f %f B\n", (2*x6 - x5)*L, zref + (2*y6 - y5)*Y);  # P7
           }
          }'




