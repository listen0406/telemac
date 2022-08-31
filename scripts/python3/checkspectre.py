#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief check if the parameters of discretisation ar able to represent the chosen spectrum.
          The spectrum is a Jonswap spectrum with a chosen peak frequency.
          This spectrum is typically what the spectrum imposed at the boundary of Tomawac
"""
import argparse
import os
import numpy as np
from execution.telemac_cas import TelemacCas

def create_frequencies_discretization(fmin, ratio, nfreq):
    """
    Create a set of frequencies as a geometric progression of ratio ratio with minimal frequency fmin  
    @param fmin minimal frequency
    @param ratio ratio of the geometric progression
    @param nfreq number of frequencies
    """
    frequencies = np.array([fmin * ratio**i for i in range(nfreq)])

    return frequencies

def jonswap(frequencies, fpeak, gamma, alpha=0.0081):
    """
    calculate the JONSWAP spectrum for a set of frequencies
    @param frequencies the table of frequencies
    @param fpeak the peak frequency
    @param gamma a parameter of the jonswap function
    @alpha the phillips constant.
    """
    gravity = 9.81
    deupi = 2*np.pi
    coefficient = alpha*gravity**2/(deupi**4)
    spectrum = np.zeros(len(frequencies))
    arg1 = np.zeros(len(frequencies))
    mask = frequencies < fpeak
    # arg1 arg2 and arg3 are temporary results.
    arg1[mask] = gamma*np.exp(-0.5*((frequencies[mask]-fpeak)/(0.07*fpeak))**2)
    mask = frequencies >= fpeak
    arg1[mask] = gamma*np.exp(-0.5*((frequencies[mask]-fpeak)/(0.09*fpeak))**2)
    arg2 = np.exp(-1.25*(fpeak/frequencies)**4)
    arg3 = coefficient/(frequencies**5)
    spectrum = arg1*arg2*arg3
    return spectrum

def plot(frequencies, spectrum, file_output=None):
    """
    Plot the spectrum and save to a file.
    @param frequencies abscissae
    @param spectrum the spectrum to plot
    @param file_output the name of the PNG file to save in. 
    """
    import matplotlib.pyplot as plt
    __, axe = plt.subplots(figsize=(12, 10))
    axe.plot(frequencies, spectrum)
    axe.set_xlabel("frequencies")
    axe.set_ylabel("spectrum")
    if file_output is not None:
        plt.savefig(file_output)
        plt.close(1)
        print('Saving figure ', ' in ', file_output)
    else:
        plt.show()
    del plt

def main():
    """
    program principal give a plot of the spectrum defined in a TOMAWAC cas file
    """
    parser = argparse.ArgumentParser(description='Check spectral discretization')

    parser.add_argument("cas_file",
                        default=None,
                        help="The TOMAWAC cas file")

    parser.add_argument("--png",
                        dest='png_file',
                        default=None,
                        help="Save a plot of the data in a PNG file")

    args = parser.parse_args()
    png_file = args.png_file
    cas_file = args.cas_file
    hometel = os.getenv("HOMETEL")
    dico = hometel+'/sources/tomawac/tomawac.dico'
    cas = TelemacCas(cas_file, dico)
    min_frequency = cas.get("MINIMAL FREQUENCY")
    ratio = cas.get("FREQUENTIAL RATIO")
    nfreq = cas.get("NUMBER OF FREQUENCIES")
    frequencies = create_frequencies_discretization(min_frequency, ratio, nfreq)

    peak_frequency = cas.get("BOUNDARY PEAK FREQUENCY")
    peak_factor = cas.get("BOUNDARY PEAK FACTOR")
    alpha = cas.get("BOUNDARY PHILLIPS CONSTANT")
    spectrum = jonswap(frequencies, peak_frequency, peak_factor, alpha=alpha)

    plot(frequencies, spectrum, file_output=png_file)

if __name__ == "__main__":
    main()
