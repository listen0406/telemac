#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief check if the discretisation is good for the chosen spectrum.
"""
import argparse
import os
import numpy as np
from execution.telemac_cas import TelemacCas

def frequence(fmin, ratio, nfreq):
    """
    discretize the frequencies
    @param fmin minial frequency
    @param ratio ratio of the geometric progression
    @param nfreq number of frequencies
    """
    freqs = np.array([fmin * ratio**i for i in range(nfreq)])

    return freqs

def jonswap(freqs, fpeak, gamma, alpha=0.0081):
    """
    calculate the jonswap for a set of frequencies
    @param freqs the table of frequencies
    @param fpeak the peak frequency
    @param gamma a parameter of the jonswap function
    @alpha the phillips constant.
    """
    gravit = 9.81
    deupi = 2*np.pi
    coef = alpha*gravit**2/(deupi**4)
    spec = np.zeros(len(freqs))
    arg1 = np.zeros(len(freqs))
    mask = freqs < fpeak
    arg1[mask] = gamma*np.exp(-0.5*((freqs[mask]-fpeak)/(0.07*fpeak))**2)
    mask = freqs >= fpeak
    arg1[mask] = gamma*np.exp(-0.5*((freqs[mask]-fpeak)/(0.09*fpeak))**2)
    arg2 = np.exp(-1.25*(fpeak/freqs)**4)
    arg3 = coef/(freqs**5)
    spec = arg1*arg2*arg3
    return spec

def plot(freq, spectrum, filesor=None):
    """
    plot the spectrum and save to a file.
    @param freq abscissae
    @param spectrum the spectrum to plot
    """
    import matplotlib.pyplot as plt
    __, axe = plt.subplots(figsize=(12, 10))
    axe.plot(freq, spectrum)
    axe.set_xlabel("frequencies")
    axe.set_ylabel("spectrum")
    if filesor is not None:
        plt.savefig(filesor)
        plt.close(1)
        print('Saving figure ', ' in ', filesor)
    else:
        plt.show()
    del plt

def main():
    """
    program principal give a plot of the spectrum defined in a cas file
    """
    parser = argparse.ArgumentParser(description='check spectral discretisation')

    parser.add_argument("cas_file",
                        default=None,
                        help="the tomawac cas file")

    parser.add_argument("--png",
                        dest='png_file',
                        default=None,
                        help="Save a plot of data in a png file")

    args = parser.parse_args()
    png_file = args.png_file
    cas_file = args.cas_file
    hometel = os.getenv("HOMETEL")
    dico = hometel+'/sources/tomawac/tomawac.dico'
    cas = TelemacCas(cas_file, dico)
    minfrequency = cas.get("MINIMAL FREQUENCY")
    ratio = cas.get("FREQUENTIAL RATIO")
    nfreq = cas.get("NUMBER OF FREQUENCIES")
    frequencies = frequence(minfrequency, ratio, nfreq)

    peak_frequency = cas.get("BOUNDARY PEAK FREQUENCY")
    peak_factor = cas.get("BOUNDARY PEAK FACTOR")
    alpha = cas.get("BOUNDARY PHILLIPS CONSTANT")
    spectrum = jonswap(frequencies, peak_frequency, peak_factor, alpha=alpha)

    plot(frequencies, spectrum, filesor=png_file)

if __name__ == "__main__":
    main()
