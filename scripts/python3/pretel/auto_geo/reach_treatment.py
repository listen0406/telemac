"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Functions to calculate on a reach :
    > Get the maximal elevations
    > Import maximal elevations or find them
    > Estimate bottom elevations
    > Update maximal elevations value after bottom calculation
    > Estimate normal depth at the downstream profile
"""
# =============== Libraries ===============
# System handle
import os.path  # files path

import numpy as np

# Our functions
from auto_geo.geometries import get_profiles, import_geometry
from auto_geo.data_manipulation import load_data_excel
from auto_geo.section_treatment import interpolate_profile, moving_average,\
    get_surface, get_perimeter
from auto_geo.checks import check_zmax
from auto_geo.plots import visualize_interpolation

# =========================================


def get_z_max(reach):
    """
    Get the maximal elevations on the left and right side of the
    'i_sect' + 1 profile of 'reach'

    !!! Assume the bed is not contained in only half the section !!!

    Parameters
    ----------
    reach : Reach class
        Reach

    Returns
    -------
    z_max : numpy array, size = (reach.nsections, 2)
        Maximum elevation on left and right side (in that order)

    """
    z_max = np.zeros((reach.nsections, 2))
    for i_sect in range(reach.nsections):
        y_values, z_values = get_profiles(reach, i_sect)
        mid = int(len(z_values) / 2) + 1  # Middle of the section
        z_max[i_sect, 0] = max(z_values[0: mid])  # Left max
        z_max[i_sect, 1] = max(z_values[mid - 1:])  # Right max
    return z_max


def import_or_find_zmax(height_given, reach, height_info):
    """
    Import zmax (or max water height) from files or find zmax on reach

    Parameters
    ----------
    height_given : bool
        True if the heights are given by the user, False otherwise
    reach : Reach class
        Reach
    height_info : list, len = 7
        List of informations concerning the given heights :

        [height_file_path, height_file_name,
        height_format,
        sheet_name_h, column_name_h, row_start_h,
        number_of_columns]

        where : o height_file_path : str
                    File path
                o height_file_name : str
                    File name
                o height_format  : {"water","level"}
                    If the data given is water height or elevation
                o sheet_name_h : str
                    Sheet name
                o column_name_h : upper case chr
                    Starting column name
                o row_start_h : int
                    Starting row (no headings)
                o number_of_columns : {1,2}
                    Number of columns

    Returns
    -------
    z_max : numpy array, size = (reach.nsections, 2)
        Maximum elevation on left and right side (in that order)
        Is full of zeros if 'height_format' == "water"
    heights : numpy array size = (reach.nsections, 2) or None
        The heights are extracted from file if 'height_format' == "water"
        Returns None otherwise

    """
    n_sections = reach.nsections
    [height_file_path, height_file_name,
     height_format,
     sheet_name_h, column_name_h, row_start_h,
     number_of_columns] = height_info

    if height_given:  # Import from file
        z_max = np.zeros((n_sections, 2))
        # Can be different value on right and left side of the reach

        if height_format == "water":  # Water level intialization
            heights = np.zeros((n_sections, 2))

        file = os.path.join(height_file_path, height_file_name)
        imported_data = load_data_excel(file, sheet_name_h, column_name_h,
                                        row_start_h, number_of_columns,
                                        n_sections)

        # If we have only one column, we copy the values for the right side
        if number_of_columns == 1:
            if height_format == "water":  # We imported water level
                heights[:, 0] = np.array(imported_data)
                heights[:, 1] = heights[:, 0]
            elif height_format == "level":  # We imported maximum level
                z_max[:, 0] = np.array(imported_data)
                z_max[:, 1] = z_max[:, 0]

        # Otherwise, we keep the firsts in the first column (left wall)
        # and the seconds in the second column (right wall)
        elif number_of_columns == 2:
            if height_format == "water":
                heights[:, 0] = np.array(imported_data[0:n_sections])
                heights[:, 1] = np.array(imported_data[n_sections:])
            elif height_format == "level":
                z_max[:, 0] = np.array(imported_data[0:n_sections])
                z_max[:, 1] = np.array(imported_data[n_sections:])

    elif not height_given:  # Look for local maximum on each side
        z_max = get_z_max(reach)

    if not height_given or height_format == "level":
        heights = None  # In that cases, we do not need heights

    return z_max, heights


def calculate_bottom_elevation(reach, dy, widths,
                               z_max, heights_info, plot_info):
    """
    Generate the bottom array for the reach and update the z_max array if
    we were given maximal water heights

    Parameters
    ----------
    reach : Reach class
        Reach
    dy : float
        Spacestep for interpolation
    widths : list of floats
        List of widths for each section
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)
        Is full of zeros if the user gave maximal water height
        Will be updated here after the calculation of bottom elevations
    heights_info : list, len = 3

        [height_given, height_format, heights]

        where:
            o height_given : bool
                True if the height were given by the user, False otherwise.
            o height_format : {"water","level"}
                "water" if the user gave a water depth
                "level" if it was an elevation
            o heights : numpy array of floats
                The heights extracted from file
    plot_info : list, len = 5
        [plot_display, PF_to_display,
                 colors, font_size, font_size_title, marker]
        where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o PF_to_display : int
                Number of the section we want to check
            o font_size : float
                Figure font size, default = 10
            o font_size_title : float,
                Figure title font size, default = 30
            o marker : float
                Figure marker size, default = 8

    Returns
    -------
    bottom : Numpy array, size = (reach.nsections, 1)
        Bottom elevations
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)

    Raises
    ------
    ValueError :
       The bottom elevation is above the maximal elevation (check_zmax)
        """

    # Take the information from the heights_info list
    [height_given, height_format, heights] = heights_info

    # It begins
    n_sections = reach.nsections
    bottom = np.zeros(n_sections)  # Initialize bottom levels
    for i_sect in range(n_sections):
        # Interpolate each profile before calculation
        interpolated_profile = interpolate_profile(reach, i_sect, dy)

        # === PLOT TO CHECK THE INTERPOLATION AND 'z_max' of a given section
        visualize_interpolation(reach, i_sect, interpolated_profile,
                                height_given, height_format, plot_info, z_max)

        # Moving average on the interpolated profile
        mving_avg = moving_average(interpolated_profile,
                                   widths[i_sect])
        bottom[i_sect] = min(mving_avg)  # We keep the minimum for that PF

    # We update the z_max value if it were maximal water height
    z_max = update_z_max(height_given, height_format,
                         z_max, heights, bottom)
    # We check that all z_max are above bottom elevations (element by element)
    check_zmax(bottom, z_max)

    return bottom, z_max


def update_z_max(height_given, height_format, z_max, heights, bottom):
    """
    Update the 'z_max' array if we had the maximal water height
    'z_max' = bottom elevation + maximal water height

    Parameters
    ----------
    height_given : bool
        True if the height were given by the user, False otherwise.
    height_format : {"water","level"}
        "water" if the user gave a water depth, "level" if it was an elevation
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)
    heights : numpy array
        The heights extracted from file
    bottom : Numpy array
        Bottom elevations

    Returns
    -------
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)
    """

    if height_given and height_format == "water":
        # Create a [bottom, bottom] numpy array for convenience
        double_bottom = np.zeros((len(bottom), 2))
        double_bottom[:, 0] = bottom
        double_bottom[:, 1] = bottom
        # From the water level, deduce zmax
        z_max = double_bottom + heights
    return z_max


def determine_dwnstr_h(reach, inflow, k):
    """
    Give an approximation for the normal height downstream by Strickler formula
    Hyp. : the bottom is taken as the minimum elevation of profiles

    Parameters
    ----------
    reach : Reach class
        The reach
    inflow : float
        Upstream flow
    k : float
        Strickler coefficient.

    Returns
    -------
    dwstr_z : float
        Normal elevation

    Raises
    ------
    ValueError:
        If the calculated elevation of the last section is higher than the one
        before - In that case, you should evaluate the downstream condition
        manually

    Notes
    -----
    We consider the reach to be organized in a particular order aka
    the biggest pk corresponds to the downstream section
    """
    [i_sect, i_sect_bef] = find_downstream_number(reach)

    # Get downstream profiles and their pks
    y_values_dwn, z_values_dwn = get_profiles(reach, i_sect)
    y_values_before, z_values_before = get_profiles(reach, i_sect_bef)
    dwn_sect = reach.sections[i_sect + 1]  # Downstream section
    pk_dwn = dwn_sect.pk  # Its pk
    bef_sect = reach.sections[i_sect_bef + 1]  # Its neighbour
    pk_bef = bef_sect.pk  # Its pk
    # Bottom elevations
    bot_dwn = min(z_values_dwn)
    bot_bef = min(z_values_before)

    # Slope
    slope = (bot_bef - bot_dwn) / abs((pk_bef - pk_dwn))
    if bot_bef - bot_dwn < 0:
        raise ValueError('The downstream slope is negative,\
                         can not compute normal height')

    # Dichotomy based on Strickler formula to find inflow
    epsilon = 0.01  # Acceptable error for Q in m3/s
    max_el = max(z_values_dwn)  # Maximum elevation
    maxi = max_el
    mini = bot_dwn
    elevation = np.average([max_el, bot_dwn])  # Middle value
    h = elevation - bot_dwn
    area = get_surface(y_values_dwn, z_values_dwn, elevation)
    perimeter = get_perimeter(y_values_dwn, z_values_dwn, elevation)
    hydraulic_r = area / perimeter
    Q_eval = k * hydraulic_r ** (2 / 3) * np.sqrt(slope) * area

    while abs(Q_eval - inflow) > epsilon:
        # The function Q = f(h) is increasing function
        if Q_eval < inflow:  # Q is too small
            mini = elevation  # Boost elevation
        else:
            maxi = elevation  # Lower elevation
        elevation = np.average([maxi, mini])  # Lower elevation
        # Reevaluate
        h = elevation - bot_dwn
        area = get_surface(y_values_dwn, z_values_dwn, elevation)
        perimeter = get_perimeter(y_values_dwn, z_values_dwn, elevation)
        hydraulic_r = area / perimeter
        Q_eval = k * hydraulic_r ** (2 / 3) * np.sqrt(slope) * area
        #print(f'{inflow:.2f} <-- {Q_eval:.2f}')
    dwstr_z = round(elevation, int(-np.log10(epsilon)))  # Round to precision

    print(f"Normal elevation estimated : {elevation:.1f}m")

    return dwstr_z


def find_downstream_number(reach):
    """
    Find the index for the  2 downstream sections (corresponds to the biggest pk)

    Parameters
    ----------
    reach : Reach class
        The reach

    Returns
    -------
    index : list of int
        The index of the downstream section in 'reach' and the one before

    Notes
    -----
    This script is heavy but always right
    """
    n_sections = reach.nsections
    # Initialize variables at first profile value
    index = 0
    PF1 = reach.sections[index + 1]
    maxi = PF1.pk
    maxi2 = maxi
    index2 = index
    # Loop on sections for the maximum pk
    for i_sect in range(n_sections):
        section = reach.sections[i_sect + 1]
        pk = section.pk
        if pk > maxi:  # Keep the biggest pk
            index = i_sect
            maxi = pk
    if index == 0:  # Correct the initialization of maxi2 if it is already
        # the max --> the second profile
        index2 = 1
        PF2 = reach.sections[index2 + 1]
        maxi2 = PF2.pk
    # Loop on sections for the 2nd maximum
    for i_sect in range(n_sections):
        if i_sect != index:  # Keep out the previous pk
            section = reach.sections[i_sect + 1]
            pk = section.pk
            if pk > maxi2:
                index2 = i_sect
                maxi2 = pk
    return [index, index2]

# === Test part ===
if __name__ == '__main__':
    print('Test of : find_downstream_number')
    # Find downstream number
    cas_test_files_path = \
        '/home/e30181/PYTHOON/courlis_on_stage/geo_generation/Example/unittest'
    geometry_file = os.path.join(cas_test_files_path, 'downstream1.geo')
    reach, n_sections, pks = import_geometry(geometry_file)
    print('The two downstream profiles are in position : ')
    print(find_downstream_number(reach))
    print('Real answer is [0 1]')

    geometry_file = os.path.join(cas_test_files_path, 'downstream35.geo')
    reach, n_sections, pks = import_geometry(geometry_file)
    print('The two downstream profiles are in position : ')
    print(find_downstream_number(reach))
    print('Real answer is [34 33]\n')
