#!/usr/bin/env python
"""Simple tool to read fluxlines


"""

#import matplotlib as mpl
#mpl.use('Agg')

import sys
from os import path
from math import pow,sqrt
import numpy as np
import matplotlib.pyplot as plt
import matplotlib
matplotlib.rcParams['mathtext.fontset'] = 'custom'
matplotlib.rcParams['mathtext.rm'] = 'Bitstream Vera Sans'
matplotlib.rcParams['mathtext.it'] = 'Bitstream Vera Sans:italic'
matplotlib.rcParams['mathtext.bf'] = 'Bitstream Vera Sans:bold'





####################################################### LEO FLUXLINE ##########

infile = "out_susp.dat"

#read the cas file and search for some basic infos
f = open(infile)

number_of_fluxlines = 0
number_of_classes = 0
number_of_steps = 0

for line in f:
    
    ###---- FLUXLINE INFO ---
    if ("FLUXLINES FOUND ") in line:
        values = line.split()
        number_of_fluxlines = int(values[2])
        
#    if ("FLUXLINE  1") in line:
    if ("SECTION   1:") in line:
        values = line.split()
#        number_of_classe s = max(int(values[3]),number_of_classes)
        number_of_steps += 1
f.close()            

print("number_of_classes",number_of_classes);
print("number_of_steps",number_of_steps);
print("number_of_fluxlines",number_of_fluxlines);

""" Data structure

fluxline_data =
         --> includes: matrix for each fluxline   
          ---> matrix includes: time sumclass1 summclass2 ... flux  

"""

fluxline_data = []
fluxline_data = np.zeros((number_of_steps,4))
fluxline_data_gai = []
fluxline_data_gai = np.zeros((number_of_steps,4))
fluxline_data_susp = []
fluxline_data_susp = np.zeros((number_of_steps,5))

f = open(infile)
step = -1
stepgai = -1
stepsusp = -1
for line in f:

    # delta fluxlines
    if ("fluxlines 3-2") in line:
        values = line.split()
        step += 1
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltaflux =  abs(float(values[2]))
            sumdeltaFlux = abs(float(values[3]))
            fluxline_data[step][0] = step
            fluxline_data[step][1] = deltaflux
# delta fluxsusp
    if ("fluxsusp 3-2") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltafluxsusp =  abs(float(values[2]))
            sumdeltaFlux = abs(float(values[3]))
            fluxline_data_susp[step][3] = deltafluxsusp

# delta sections 
    if ("sections 3-2") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltasections =  abs(float(values[3]))
            fluxline_data[step][2]=deltasections
# delta sectionssusp 
    if ("susp_sec 3-2") in line:
        values = line.split()
        stepsusp +=1
        #check for cases where the file is not fully written
        if len(values) == 3:
            deltasectionssusp =  abs(float(values[2]))
            fluxline_data_susp[stepsusp][0] = stepsusp            
            fluxline_data_susp[stepsusp][1] = deltasectionssusp            

# MASSBOX 
    if ("MASSBOX") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltamass =  abs(float(values[2]))
            fluxline_data[step][3]=deltamass

    # delta fluxlines gaia
    if ("fluxlinegai 3-2") in line:
        values = line.split()
        stepgai += 1
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltaflux =  abs(float(values[2]))
            sumdeltaFlux = abs(float(values[3]))
            fluxline_data_gai[stepgai][0] = stepgai
            fluxline_data_gai[stepgai][1] = deltaflux

# delta sections 
    if ("sectiongai 3-2") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltasections =  abs(float(values[3]))
            fluxline_data_gai[stepgai][2]=deltasections

# MASSBOX BEDLOAD
    if ("MASSBOGAI") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 4:
            deltamass =  abs(float(values[1]))
            fluxline_data_gai[stepgai][3]=deltamass

# MASSBOX SUSPENSION
    if ("MASSSUSP") in line:
        values = line.split()
        #check for cases where the file is not fully written
        if len(values) == 3:
            deltasusp =  abs(float(values[2]))
            fluxline_data_susp[stepsusp][2]=deltasusp
            fluxline_data_susp[stepsusp][4]=deltasusp-fluxline_data_gai[stepgai][3]
# solid discharge
#    if ("MYCLASS") in line:
#        values = line.split()
        
        #check for cases where the file is not fully written
#        if len(values) == 8:
        
#            fluxline = int(values[1]) 
#            sedimentclass = int(values[3])
#            time = float(values[6])
#            flux =  abs(float(values[4]))
#            sumFlux = abs(float(values[5]))
        
#            if sedimentclass == 1:
#                if fluxline == 1:
#                    step += 1

#                fluxline_data[fluxline-1][step][0] = time

#            fluxline_data[fluxline-1][step][sedimentclass] = sumFlux
#            fluxline_data[fluxline-1][step][number_of_classes + sedimentclass] = flux            
f.close()

####################################################### END LEO FLUXLINE ##########


####################################################### END LEO MASSBOX ###########




#######
#make a plot at one fluxline


#Schnitt 
myFluxline1 = fluxline_data #gesamt
myFluxlinegai1 = fluxline_data_gai
myFluxlinesusp = fluxline_data_susp

print(number_of_steps);

class_to_plot = 1
colors = ['darkorange', 'darkorchid', 'steelblue', \
          'turquoise','green','pink','darksalmon','black',"grey","brown"]

colors = ['darkorange', 'darkorchid', 'steelblue', 'green','pink','darksalmon']

class_to_plot = 1
    
#plt.figure(figsize=(8,8),dpi=300)
#plot cummulative discharge    
#plt.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,1],label="fluxlines",color=colors[0],linewidth=2)
#plt.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,2],label="sections",color=colors[1],linewidth=2)
#plt.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,3],label="massbox",color=colors[2],linewidth=2, linestyle=':')
#Differenzen
#plt.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,1]-myFluxline1[0:step-1,3],label="difference fluxlines-massbox",color='red',linewidth=2,)
#plt.plot(myFluxline5[0:step-1,0]/(3600),myFluxline5[0:step-1,class_to_plot],label="fluxline 5",color=colors[4],linewidth=2)

#plt.legend(loc=4)
#plt.xlabel("$time \, (h)$")
#plt.ylabel("$\sum \, \Delta q_s \,(m^3)$")
#plt.axis([0,20.0,0.0,0.02])
#plt.tight_layout()
#plt.savefig("compare_flux_section_mass.png")
#plt.show()
#plt.close()

# PLOT hydrodynamics

fig, ax1 = plt.subplots(figsize=(8,8),dpi=300)
ax1.set_title('T2D')
ax1.set_xlabel('time (h)')
ax1.set_ylabel("$\Delta$ Volume $(m^3)$")
lns1=ax1.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,1],label="fluxlines",color=colors[0],linewidth=2)
lns2=ax1.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,2],label="sections",color=colors[1],linewidth=2)
lns3=ax1.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,3],label="massbox",color=colors[2],linewidth=2,linestyle=':')
ax1.tick_params(axis='y')

ax2 = ax1.twinx()  # instantiate a second axes that shares the same x-axis

ax2.set_ylabel('differences $\Delta$ Volume $(m^3)$')  # we already handled the x-label with ax1
lns4=ax2.plot(myFluxline1[0:step-1,0]/(7200),myFluxline1[0:step-1,2]-myFluxline1[0:step-1,3],label="difference sections-massbox",color='grey',linewidth=1,linestyle=':')
ax1.tick_params(axis='y')
ax2.tick_params(axis='y')

# Solution for having two legends
leg = lns1 + lns2 + lns3 + lns4
labs = [l.get_label() for l in leg]
ax1.legend(leg, labs, loc=0)



fig.tight_layout()  # otherwise the right y-label is slightly clipped
plt.savefig("compare.png")
plt.show()
plt.close()

# PLOT BEDLOAD MASS BALANCE

fig, ax1 = plt.subplots(figsize=(8,8),dpi=300)
ax1.set_title('Gaia')
ax1.set_xlabel('time (h)')
ax1.set_ylabel("$\Delta$ Volume $(m^3)$")
lns1=ax1.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,1],label="fluxlines",color=colors[0],linewidth=2)
lns2=ax1.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,2],label="sections",color=colors[1],linewidth=2)
lns3=ax1.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,3],label="massbox",color=colors[2],linewidth=2,linestyle=':')
ax1.tick_params(axis='y')

ax2 = ax1.twinx()  # instantiate a second axes that shares the same x-axis

ax2.set_ylabel('differences $\Delta$ Volume $(m^3)$')  # we already handled the x-label with ax1
lns4=ax2.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,2]-myFluxlinegai1[0:stepgai-1,3],label="difference sections-massbox",color='grey',linewidth=1,linestyle=':')
#lns3=ax2.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,3],label="massbox",color=colors[2],linewidth=2,linestyle=':')
ax2.tick_params(axis='y')

# Solution for having two legends
leg = lns1 + lns2 + lns3 + lns4
labs = [l.get_label() for l in leg]
ax1.legend(leg, labs, loc=0)

fig.tight_layout()  # otherwise the right y-label is slightly clipped
plt.savefig("comparegai.png")
plt.show()
plt.close()

# PLOT SUSPENSION MASS BALANCE

fig, ax1 = plt.subplots(figsize=(8,8),dpi=300)
ax1.set_title('Suspension')
ax1.set_xlabel('time (h)')
ax1.set_ylabel("$\Delta$ Volume $(m^3)$")
#lns1=ax1.plot(myFluxlinesusp[0:stepsusp-1,0]/(7200),myFluxlinesusp[0:stepsusp-1,3],label="fluxlines",color=colors[0],linewidth=2)
#lns2=ax1.plot(myFluxlinesusp[0:stepsusp-1,0]/(7200),myFluxlinesusp[0:stepsusp-1,1],label="sections",color=colors[1],linewidth=2)
lns5=ax1.plot(myFluxlinesusp[0:stepsusp-1,0]/(7200),myFluxlinesusp[0:stepsusp-1,2],label="massbox",color=colors[2],linewidth=2,linestyle=':')
lns3=ax1.plot(myFluxlinesusp[0:stepsusp-1,0]/(7200),myFluxlinesusp[0:stepsusp-1,4],label="massbox-massbox-bedload",color=colors[3],linewidth=2,linestyle=':')
ax1.tick_params(axis='y')

ax2 = ax1.twinx()  # instantiate a second axes that shares the same x-axis

ax2.set_ylabel('differences $\Delta$ Volume $(m^3)$')  # we already handled the x-label with ax1
#lns4=ax2.plot(myFluxlinesusp[0:stepsusp-1,0]/(7200),myFluxlinesusp[0:stepsusp-1,3]-myFluxlinesusp[0:stepsusp-1,4],label="difference fluxlines-massbox",color='grey',linewidth=1,linestyle=':')
#lns3=ax2.plot(myFluxlinegai1[0:stepgai-1,0]/(7200),myFluxlinegai1[0:stepgai-1,3],label="massbox",color=colors[2],linewidth=2,linestyle=':')
ax2.tick_params(axis='y')

# Solution for having two legends
leg = lns1 + lns2 + lns3 + lns4 +lns5
labs = [l.get_label() for l in leg]
ax1.legend(leg, labs, loc=0)

fig.tight_layout()  # otherwise the right y-label is slightly clipped
plt.savefig("comparesusp.png")
plt.show()
plt.close()
