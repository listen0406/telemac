#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Thu Oct 28 17:24:57 2021

@author: J74379
"""



from data_manip.extraction.telemac_file import TelemacFile
import numpy as np
from scipy.optimize import curve_fit
import matplotlib.pyplot as plt
from scipy.signal import argrelextrema

#%%

#####################################################################
# FONCTIONS UTILISEES LOCALEMENT
#####################################################################

def affine(x,a,b):
    return a*x+b

def rel_disp(w,d):
    prec=1e-12
    g=9.81
    k0=w**2/g
    f1=1.
    while np.abs(f1)>prec :
        vk0=np.array([k0-prec, k0, k0+prec])
        f0=w**2 * np.ones(3)-g*vk0*np.tanh(vk0*d)
        df0=(f0[2]-f0[0])/2/prec
        k0=k0-f0[1]/df0
        f1=w**2-g*k0*np.tanh(k0*d)
    return k0

### FONCTIONS JONSWAP
        
def JONSWAP(f,f_pic,H,gamma):
    sigma_a=0.07
    sigma_b=0.09

    #Calcul classique
    #aux = g**2 * (2*np.pi)**(-4)
    #Calcul TOMAWAC avec Hm0
    alpha=0.0624/(0.23+0.0336*gamma-0.185/(1.9+gamma))
    aux = H**2 * f_pic**4
    E=np.zeros(len(f))
    
    for i in range(len(f)):
        # if i%2==0:
        #     print('i='+str(i))
        if f[i]<f_pic :
            E[i]= alpha * aux * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f[i]/f_pic-1)/sigma_a)**2))
        else:
            E[i]= alpha * aux * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f[i]/f_pic-1)/sigma_b)**2))
    return E

def JONSWAP_sig(f,f_pic,H,gamma,sigma_a,sigma_b):

    #Calcul classique
    #aux = g**2 * (2*np.pi)**(-4)
    #Calcul TOMAWAC avec Hm0
    alpha=0.0624/(0.23+0.0336*gamma-0.185/(1.9+gamma))
    aux = H**2 * f_pic**4
    E=np.zeros(len(f))
    
    for i in range(len(f)):
        # if i%2==0:
        #     print('i='+str(i))
        if f[i]<f_pic :
            E[i]= alpha * aux * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f[i]/f_pic-1)/sigma_a)**2))
        else:
            E[i]= alpha * aux * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f[i]/f_pic-1)/sigma_b)**2))
    return E

def JONSWAP_scal(f,f_pic,H,gamma,sigma_a,sigma_b):
    # sigma_a=0.07
    # sigma_b=0.09
    
    #Calcul classique
    #aux = g**2 * (2*np.pi)**(-4)
    #Calcul TOMAWAC avec Hm0
    alpha=0.0624/(0.23+0.0336*gamma-0.185/(1.9+gamma))
    aux = H**2 * f_pic**4
    E=0.
    if f<f_pic :
        E= alpha * aux * f**(-5) * np.exp(-1.25*(f/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f/f_pic-1)/sigma_a)**2))
    else:
        E= alpha * aux * f**(-5) * np.exp(-1.25*(f/f_pic)**(-4)) * gamma**(np.exp(-0.5*((f/f_pic-1)/sigma_b)**2))
    return E

def biJONSWAP(f,f_pic1,H1,gamma1,sigma_a1,sigma_b1,f_pic2,H2,gamma2,sigma_a2,sigma_b2):
    # sigma_a=0.07
    # sigma_b=0.09
    
    #Calcul classique
    #aux = g**2 * (2*np.pi)**(-4)
    #Calcul TOMAWAC avec Hm0
    alpha1=0.0624/(0.23+0.0336*gamma1-0.185/(1.9+gamma1))
    aux1 = H1**2 * f_pic1**4
    alpha2=0.0624/(0.23+0.0336*gamma2-0.185/(1.9+gamma2))
    aux2 = H2**2 * f_pic2**4
    E1=np.zeros(len(f))
    E2=np.zeros(len(f))

    for i in range(len(f)):
        # if i%2==0:
        #     print('i='+str(i))
        if f[i]<f_pic1 :
            E1[i]= alpha1 * aux1 * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic1)**(-4)) * gamma1**(np.exp(-0.5*((f[i]/f_pic1-1)/sigma_a1)**2))
        else:
            E1[i]= alpha1 * aux1 * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic1)**(-4)) * gamma1**(np.exp(-0.5*((f[i]/f_pic1-1)/sigma_b1)**2))
        if f[i]<f_pic2 :
            E2[i]= alpha2 * aux2 * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic2)**(-4)) * gamma2**(np.exp(-0.5*((f[i]/f_pic2-1)/sigma_a2)**2))
        else:
            E2[i]= alpha2 * aux2 * f[i]**(-5) * np.exp(-1.25*(f[i]/f_pic2)**(-4)) * gamma2**(np.exp(-0.5*((f[i]/f_pic2-1)/sigma_b2)**2))
    return E1+E2

def biJONSWAP_scal(f,f_pic1,H1,gamma1,sigma_a1,sigma_b1,f_pic2,H2,gamma2,sigma_a2,sigma_b2):
    # sigma_a=0.07
    # sigma_b=0.09
    
    #Calcul classique
    #aux = g**2 * (2*np.pi)**(-4)
    #Calcul TOMAWAC avec Hm0
    alpha1=0.0624/(0.23+0.0336*gamma1-0.185/(1.9+gamma1))
    aux1 = H1**2 * f_pic1**4
    alpha2=0.0624/(0.23+0.0336*gamma2-0.185/(1.9+gamma2))
    aux2 = H2**2 * f_pic2**4
    E1=0.
    E2=0.


    # if i%2==0:
    #     print('i='+str(i))
    if f<f_pic1 :
        E1= alpha1 * aux1 * f**(-5) * np.exp(-1.25*(f/f_pic1)**(-4)) * gamma1**(np.exp(-0.5*((f/f_pic1-1)/sigma_a1)**2))
    else:
        E1= alpha1 * aux1 * f**(-5) * np.exp(-1.25*(f/f_pic1)**(-4)) * gamma1**(np.exp(-0.5*((f/f_pic1-1)/sigma_b1)**2))
    if f<f_pic2 :
        E2= alpha2 * aux2 * f**(-5) * np.exp(-1.25*(f/f_pic2)**(-4)) * gamma2**(np.exp(-0.5*((f/f_pic2-1)/sigma_a2)**2))
    else:
        E2= alpha2 * aux2 * f**(-5) * np.exp(-1.25*(f/f_pic2)**(-4)) * gamma2**(np.exp(-0.5*((f/f_pic2-1)/sigma_b2)**2))
    return E1+E2


#%%

spefile = TelemacFile('/home/D14448/telemac/examples/tomawac/ST4/SPECTRE.spe') ##SEULE CHOSE A MODIFIER
points = spefile.get_list_spectrum_points() 
freqs, dfreq = spefile.get_spectrum_freq()

nf=len(freqs)
ns=len(points)
mean_spectra=np.zeros((nf,ns))

for j, el in enumerate(points):
    mean_spectra[:,j] = spefile.get_spectrum(el, 78)[1]
    for k in range(30):
        mean_spectra[:,j] += spefile.get_spectrum(el, 79+k)[1]
mean_spectra=mean_spectra/31

fpi=np.zeros(ns)
ifp=np.zeros(ns,dtype=int)
Hm0=np.zeros(ns)
fhg0=np.zeros((ns,5))

# Identification de la fréquence pic et de l'énergie du spectre total
for j in range(ns):
    ifp[j]=np.argmax(mean_spectra[:,j]) #Indice de fp
    fpi[j]= freqs[ifp[j]]
    Hm0[j]=4*np.sqrt(np.trapz(mean_spectra[:,j],x=freqs)) #Hs du spectre 
###    
### CURVE FIT 1 : PIC PRINCIPAL 
### -> initialisé avec f et Hm0 du spectre mesuré et gamma=3.3
### - Calcul de la fréquence pic du JONSWAP ajusté
### - Calcul de l'énergie propre au clapot    
    popt, pcov = curve_fit(JONSWAP_sig, freqs, mean_spectra[:,j], p0=[fpi[j], Hm0[j], 3.3, 0.07,0.09], bounds=([fpi[j]-0.01,-np.inf,1.,0.05,0.05], [fpi[j]+0.01,np.inf,np.inf,0.2,0.2]),method='trf')
    fhg0[j,:]=popt

        
#%%
testsonde=6
plt.figure(1)
plt.ylabel('E (cm²/Hz)')
plt.xlabel('f (Hz)')
plt.ylim(0,max(mean_spectra[:,testsonde-1]))
plt.xlim(0.,0.5)
plt.plot(freqs,mean_spectra[:,testsonde-1], label='Spectre bimodal mesuré')
plt.plot(freqs,JONSWAP_sig(freqs, fhg0[testsonde-1,0], fhg0[testsonde-1,1], fhg0[testsonde-1,2], fhg0[testsonde-1,3], fhg0[testsonde-1,4]),label='JONSWAP ajusté')
plt.legend()
plt.show()
#%%

#SOUSTRACTION : SPECTRE MESURE - SPECTRE AJUSTE

spectre2=np.array(mean_spectra)
for j in range(ns):
    spectre2[:,j]-=JONSWAP_sig(freqs, fhg0[j,0], fhg0[j,1], fhg0[j,2], fhg0[j,3], fhg0[j,4])
    #mise à zéro des valeurs négatives 
    for i in range(nf):
        if spectre2[i,j]<0:
            spectre2[i,j]=0.
    
#%%
testsonde=6
plt.figure(2)
plt.ylabel('E (cm²/Hz)')
plt.xlabel('f (Hz)')
plt.ylim(0,max(mean_spectra[:,testsonde-1]))
plt.xlim(0.,0.5)
plt.plot(freqs,mean_spectra[:,testsonde-1], label='Spectre bimodal mesuré')
plt.plot(freqs,spectre2[:,testsonde-1], label='Spectre résultant de la soustraction')
plt.legend()
plt.show()
#%%
#ON CHERCHE LA FP ET LA HM0 DU SPECTRE RESULTANT DE LA SOUSTRACTION
fpi=np.zeros(ns)
ifp=np.zeros(ns,dtype=int)
Hm0=np.zeros(ns)
fhg=np.zeros((ns,10))
    
for j in range(ns):
    # Pour SHOWEX, le pic de clapot ne dépasse jamais le pic de houle donc, pour trouver sa f_p, on cherche le max local qui a la plus haute fréquence
    ifp[j]=argrelextrema(spectre2[:,j], np.greater)[0][-1] #Indice de fp
    fpi[j]=freqs[ifp[j]]  #fp
    # fpi_clapot=0.6
    Hm0[j]=4*np.sqrt(np.trapz(spectre2[:,j],x=freqs)) #Hs du spectre
    
    ### CURVE FIT 2 : PIC PRINCIPAL + SECONDAIRE 
    ### principal -> initialisé avec f, Hm0 et gamma du spectre ajusté
    ### secondaire -> initialisation de f, Hm0 sur le spectre résultant de la soustraction
    ### et gamma = 3.3
    
    popt, pcov = curve_fit(biJONSWAP, freqs, mean_spectra[:,j], p0=[fhg0[j,0],fhg0[j,1],fhg0[j,2],fhg0[j,3],fhg0[j,4],fpi[j], Hm0[j], 3.3,0.07,0.09], bounds=([-np.inf,-np.inf,1., 0.05,0.05,-np.inf,-np.inf,1., 0.05,0.05], [np.inf,np.inf,np.inf, 0.2,0.2,np.inf,np.inf,np.inf, 0.2,0.2]), method='trf')
    
    fhg[j,:]=popt
        
#%%
testsonde=1
plt.figure(3)
#plt.yscale('log')
plt.ylabel('E (cm²/Hz)')
plt.xlabel('f (Hz)')
#plt.ylim(0.,N_fpi[testsonde-1])
plt.xlim(0.,0.5)
plt.ylim(0,max(mean_spectra[:,testsonde-1]))
plt.plot(freqs,mean_spectra[:,testsonde-1], label='Measured bimodal spectra')
plt.plot(freqs,biJONSWAP(freqs, fhg[testsonde-1,0], fhg[testsonde-1,1], fhg[testsonde-1,2], fhg[testsonde-1,3], fhg[testsonde-1,4], fhg[testsonde-1,5], fhg[testsonde-1,6], fhg[testsonde-1,7], fhg[testsonde-1,8], fhg[testsonde-1,9]), label='bi-JONSWAP fitted')
plt.plot(freqs,JONSWAP_sig(freqs, fhg[testsonde-1,0], fhg[testsonde-1,1], fhg[testsonde-1,2], fhg[testsonde-1,3], fhg[testsonde-1,4]),label='JONSWAP +')
plt.plot(freqs,JONSWAP_sig(freqs, fhg[testsonde-1,5], fhg[testsonde-1,6], fhg[testsonde-1,7], fhg[testsonde-1,8], fhg[testsonde-1,9]),label='JONSWAP -')
plt.legend()
plt.show()
#%%

m0_c=np.zeros(ns)
m0=np.zeros(ns)
wwp=np.zeros(ns)
fp_clapot=np.zeros(ns)

for j in range(ns):
    if fhg[j,0]<fhg[j,5]:
        for i in range(nf):
            m0_c[j]+=JONSWAP_scal(freqs[i], fhg[j,5], fhg[j,6], fhg[j,7], fhg[j,8], fhg[j,9])*dfreq[i]
            m0[j]+=biJONSWAP_scal(freqs[i], fhg[j,0], fhg[j,1], fhg[j,2], fhg[j,3], fhg[j,4], fhg[j,5], fhg[j,6], fhg[j,7], fhg[j,8], fhg[j,9])*dfreq[i]
    else:
        for i in range(nf):
            m0_c[j]+=JONSWAP_scal(freqs[i], fhg[j,0], fhg[j,1], fhg[j,2], fhg[j,3], fhg[j,4])*dfreq[i]
            m0[j]+=biJONSWAP_scal(freqs[i], fhg[j,0], fhg[j,1], fhg[j,2], fhg[j,3], fhg[j,4], fhg[j,5], fhg[j,6], fhg[j,7], fhg[j,8], fhg[j,9])*dfreq[i]
    wwp[j]=m0_c[j]/m0[j]
    fp_clapot[j]=max(fhg[j,0],fhg[j,5])
