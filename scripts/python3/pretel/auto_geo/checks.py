"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Checks :
    > The maximum elevation is above bottom elevation
    > The profiles are sorted from smallest pk to largest
"""
# =============== Libraries ===============
import os.path  # files path

import numpy as np


# =========================================


def check_zmax(bottom, z_max):
    """
    Check that z_max is not below the bottom elevation

    Parameters
    ----------
    bottom : Numpy array
        Bottom elevations
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)

    Returns
    -------
    None.

    Raises
    ------
    ValueError :
       The bottom elevation is above the maximal elevation
    """
    # Create a [bottom, bottom] numpy array for convenience
    double_bottom = np.zeros((len(bottom), 2))
    double_bottom[:, 0] = bottom
    double_bottom[:, 1] = bottom
    if True in np.greater(double_bottom, z_max):  # Check if z_max is enough
        raise ValueError("The maximal level is below bottom level !")


def is_reach_upside_down(reach):
    """
    Check if the reach starts with the biggest pk (not good for mascaret)

    Parameters
    ----------
    reach : Reach class
        Reach

    Returns
    -------
    upside : bool
        True if the first pk is the biggest

    """
    pks = reach.get_section_pk_list()
    if pks[0] > pks[-1]:  # Upside down, biggest first
        return True
    else:
        return False


def check_study_files_existence(study_files):
    """
    Check the existence of the study_files

    Parameters
    ----------
    study_files : List of 2 lists of str
       List of files for the mascaret model and their extension

    Returns
    -------
    None.

    Raises
    ------
    ValueError :
        If the Mascaret files do not exist
    """
    for i in range(len(study_files[0])):
        mascaret_file = study_files[0][i]
        if not os.path.exists(mascaret_file):
            raise ValueError('f"{mascaret_file} does not exist !')
