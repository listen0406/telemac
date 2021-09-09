"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Functions to handle geometries (.geo of Mascaret class)
"""
# =============== Libraries ===============
# Mascaret class
from data_manip.formats.mascaretgeo_file import MascaretGeoFile


# =========================================


def import_geometry(geometry_file):
    """ Importation of MascaretGeoFile data with one reach

        Parameters
        ----------
        geometry_file : str, geometry file path and name

        Returns
        -------
        reach : reach class
            Reach in the geometry file
        n_sections : int
            Number of sections in 'reach'
        pks : numpy array
            Pk for each section in 'reach'

        Raises
        ------
        ValueError :
            The geometry has more than one reach

        """

    real_geo = MascaretGeoFile(geometry_file, 'geo')  # .geo format

    # Reaches
    reaches = real_geo.reaches
    n_reaches = len(reaches)
    if n_reaches != 1:
        raise ValueError("Only one reach accepted !")
    reach = reaches[1]

    # Sections of first (and only) reach
    n_sections = reach.nsections
    pks = reach.get_section_pk_list()  # x values in meters

    return reach, n_sections, pks


def get_profiles(reach, i_sect):
    """
    Get the data (y and z) for the 'i_sect' + 1 profile of reach

    Parameters
    ----------
    reach : Reach class
        Reach
    i_sect : int
        Index of sections. PF = 'i_sect' + 1

    Returns
    -------
    y_values, z_values : numpy arrays, len = reach.nsections
        Array of y and corresponding elevation values

    """
    section = reach.sections[i_sect + 1]  # Sections index starts at 1 !
    y_values = section.y  # x is constant per profile (=pk)
    z_values = section.z
    return y_values, z_values
