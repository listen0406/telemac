"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Functions to save the outputs (excel and geo file)
"""
# =============== Libraries ===============
import os.path
import numpy as np

# Excel handling
import openpyxl as pyxl

# Mascaret class
from data_manip.formats.mascaretgeo_file import MascaretGeoFile, Reach, Section

# Our functions
from auto_geo.geometries import import_geometry
from auto_geo.checks import is_reach_upside_down


# =========================================

def save_results_excel(file, pks, widths, bottom):
    """
    Save the results in an excel file ('file')

    Parameters
    ----------
    file : str
        Excel file path + name.
    pks : Numpy array
        Pk for each section
    widths : list of floats
        List of widths for each section
    bottom : Numpy array
        Bottom elevations

    Returns
    -------
    None.

    """
    n_sections = len(pks)
    results = pyxl.Workbook()
    results_sheet = results.active
    results_sheet['A1'] = 'PF ID'
    results_sheet['B1'] = 'PK [m]'
    results_sheet['C1'] = 'Width [m]'
    results_sheet['D1'] = 'Bottom [m]'
    for i_row in range(n_sections):
        results_sheet['A' + str(i_row + 2)] = i_row + 1
        results_sheet['B' + str(i_row + 2)] = pks[i_row]
        results_sheet['C' + str(i_row + 2)] = widths[i_row]
        results_sheet['D' + str(i_row + 2)] = bottom[i_row]
    results.save(file)


def save_new_geo(file, old_geo_file, widths, bottom, z_max, dy_wall, precision):
    """
    Save the new geometry in a .geo file

    Parameters
    ----------
    file : str
        New geometry file path + name
    old_geo_file : str
        Old geometry file path + name from which we copy properties such as pks
    widths : list of floats
        List of widths for each section
    bottom : Numpy array
        Bottom elevations
    z_max : numpy array, size = (len(bottom), 2)
        Maximum elevation on left and right side (in that order)
    dy_wall : float
        Offset for not-that-vertical side walls [m]
    precision : int
        Round values to 10^(-'precision')

    Returns
    -------
    new_reach : Reach class
        The new reach created and saved in 'file'

    """

    old_geo = MascaretGeoFile(old_geo_file, 'geo')  # .geo format
    old_reach, n_sections, pks = import_geometry(old_geo_file)
    pks = np.ndarray.round(pks, precision)  # Round values
    new_geo = MascaretGeoFile(file, mode='write')  # New geo file
    # The reach name is the same as the input
    new_reach = Reach(1, old_reach.name)
    new_geo.has_layers = old_geo.has_layers
    new_geo.nlayers = old_geo.nlayers
    # Mascaret likes smallest pks to largest so we need to check
    if not is_reach_upside_down(old_reach):
        start = 0
        ending = n_sections
        step = 1
    else:  # It is not, so we are going backwards
        start = n_sections - 1
        ending = -1
        step = -1

    for i_sect in range(start, ending, step):
        new_section = Section(i_sect + 1, pks[i_sect])  # Create section
        width = widths[i_sect]  # Width of the section
        simple_y = np.array([0, dy_wall, dy_wall + width,
                             width + 2 * dy_wall])
        # Rectangular with an epsilon width for the walls (dy_wall)
        simple_z = np.array([z_max[i_sect, 0], bottom[i_sect], bottom[i_sect],
                             z_max[i_sect, 1]])  # Rectangular [z+ z- z- z+]
        simple_y = np.ndarray.round(simple_y, precision)  # Round values
        simple_z = np.ndarray.round(simple_z, precision)
        new_section.set_points_from_trans(simple_y, simple_z)
        new_reach.add_section(new_section)  # Add the section to the reach

    new_geo.add_reach(new_reach)  # Add the reach to the geo

    new_geo.save(file)  # Save the file at output location
    return new_reach


def create_geoC_file(geometry_file, n_layers, layers):
    """
    Generate a Courlis geometry file corresponding to 'geometry_file'

    Parameters
    ----------
    geometry_file : str
        Path + name to the .geo file
    n_layers : int
        Number of layers
    layers : list
        [layer1_name, layer1_type, layer1_thickness,
         layer2_name, layer2_type, layer2_thickness ...]
        where :
        o layer1_name : str
            Layer name
        o layer1_type : {"constant", "table"}
            "constant" if the thickness of the layer is constant
            "table" if the thickness varies for each section
        o layer1_thickness : foat if "constant", list otherwise
            Thickness value(s)

    Returns
    -------
    None.
    """
    geometry = MascaretGeoFile(geometry_file, "geo")
    geometry_file_path, tail = os.path.split(geometry_file)
    geometry_file_name, extension = os.path.splitext(tail)
    courlis_geometry = os.path.join(geometry_file_path,
                                    geometry_file_name + '.geoC')
    for i in range(n_layers):
        name = layers[3 * i]
        layer_type = layers[3 * i + 1]
        thickness = layers[3 * i + 2]
        if layer_type == "constant":
            geometry.add_constant_layer(name, thickness)
        elif layer_type == "table":
            geometry.has_layers = True
            geometry.nlayers += 1
            geometry.layer_names.append(name)
            for _, reach in geometry.reaches.items():
                i_sect = 0
                for section in reach:
                    thickness_table = [thickness[i_sect] for i in
                                       range(section.nb_points)]
                    section.add_layer(thickness_table)
                    i_sect += 1
    geometry.save(courlis_geometry)
