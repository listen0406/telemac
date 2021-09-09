"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Hydrological and geometrical methods
"""
# =============== Libraries ===============
# System handle
import os.path  # files path

import numpy as np

# Colors
import matplotlib.pylab as pl

# Our functions
from auto_geo.geometries import import_geometry
from auto_geo.data_manipulation import load_data_excel
from auto_geo.reach_treatment import import_or_find_zmax,\
    calculate_bottom_elevation, update_z_max
from auto_geo.plots import compare_with_VisuProfils, \
    visualization_geo_3d, visualize_bottom_water, visualize_wet_area
from auto_geo.save_results import save_results_excel, save_new_geo
from auto_geo.mascaret_run import *
from auto_geo.checks import check_study_files_existence

# =========================================

def method_geo(geometry_file, widths_info,
               height_given, height_info, dy,
               plot_info, VisuProfil, outputs):
    """
    Implementation of the geometrical method to simplify a geometry

    To transform each section into a rectangular one :
        > the width is given by the user (default = VisuProfils data)
        > the bottom level is determined as the minimum of the moving average
        along this width for each section
        > the level of the side walls can either be:
            1. given by the user (water level or elevation, distinct or the
                                  same on both sides)
            2. calculated directly from the geometry as the maximum level on
            the first half of the profile and the maximum level of the second
            half (therefore z_left is not always equal to z_right)

    Parameters
    ----------
    geometry_file : str
        Geometry file path + name
    widths_info : list, len = 5

        [width_file_path, width_file_name,
     sheet_name_w, column_name_w, row_start_w]

        where:
            o width_file_path : str
                Path for the widths file directory
                (should be where VisuProfils is)
            o width_file_name : str
                Name of the widths file (should be the VisuProfils name)
            o sheet_name_w : str
                Name of the sheet for the widths, default = "Affichage"
            o column_name_w : upper case chr
                Column name for the widths, default = "N"
            o row_start_w : int
                Starting row for the widths data (no headings), default = 3
    height_given : bool
        True if the user gives a heights file, False otherwise, default = False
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
    dy : float
        Space step for the interpolation of each section, default = 1m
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
    VisuProfil : list, len = 4

        [file, sheet, columns, row]

        where:
            o file : str
                File path + name
            o sheet : str
                Sheet name
            o columns : list of two upper case chr
                Column names for pks and bottom elevations
            o row : int
                Starting row
    outputs : list, len = 5

        [output_path, geo_output_name, excel_output_name, dy_wall, precision]

        where :
            o output_path : str
                Path for files generated (.geo and excel),
                default = 'geometry_file_path'
            o geo_output_name : str
                Name for the generated geometry file (.geo),
                default = "new_geo.geo"
            o excel_output_name : str
                Name for the generated excel file, default = "results.xlsx"
            o dy_wall : float
                Offset for not-that-vertical side walls [m], default = 0
            o precision : int
                Round values to 10^(-'precision') in geometry file

    Returns
    -------
    None.

    """
    # === IMPORT GEOMETRY DATA ===
    reach, n_sections, pks = import_geometry(geometry_file)

    # === DEZIP VARIABLES ===
    # Outputs
    [output_path, geo_output_name, excel_output_name, dy_wall, precision] = \
        outputs
    # Widths
    [width_file_path, width_file_name,
     sheet_name_w, column_name_w, row_start_w] = widths_info
    # Height
    [height_file_path, height_file_name,
     height_format,
     sheet_name_h, column_name_h, row_start_h,
     number_of_columns] = height_info
    # Plot parameters
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    colors_sect = pl.cm.jet(np.linspace(0, 1, n_sections))  # Sections colormap
    plot_info_sect = [plot_display, plot_dir, PF_to_display,
                      colors_sect, font_size, font_size_title, marker]

    # === IMPORT DATA ===
    # 1) Import widths from file
    file = os.path.join(width_file_path, width_file_name)
    widths = load_data_excel(file, sheet_name_w, column_name_w, row_start_w,
                             1, n_sections)  # Only one column

    # 2) Import or find maximal level

    z_max, heights = import_or_find_zmax(height_given, reach, height_info)

    # === CALCULATION ===
    heights_info2 = [height_given, height_format, heights]
    # Calculate bottom elevations and update z_max value if necessary
    bottom, z_max = calculate_bottom_elevation(reach, dy, widths,
                                               z_max,
                                               heights_info2, plot_info)

    # === Plot to check VisuProfils results with ours
    compare_with_VisuProfils(plot_info, VisuProfil, pks, bottom)

    # Save into excel
    ouput_file = os.path.join(output_path, excel_output_name)
    save_results_excel(ouput_file, pks, widths, bottom)

    # Save into geo file
    geo_output = os.path.join(output_path, geo_output_name)
    new_reach = save_new_geo(geo_output, geometry_file,
                             widths, bottom, z_max, dy_wall, precision)

    # VISUALIZATION
    visualization_geo_3d(plot_info_sect, reach, new_reach)


def method_hydro(geometry_file,
                 mascaret_wking, inflow, K, dx,
                 normal_height, dwstr_z,
                 n_aff, aff_info,
                 height_given, height_info,
                 plot_info, compare_info, outputs):
    """
    Implementation of the hydrological method to simplify a geometry

    To transform each section into a rectangular one, a permanent mascaret
    model is ran on the geometry (results = the wet area, the average depth
                                  and the free surface level)

        > the width is taken as the wet area/h_water
        > the bottom level is taken as z_water - h_water
        > the level of the side walls can either be:
            1. given by the user (water level or elevation, distinct or the
                                  same on both sides)
            2. calculated directly from the geometry as the maximum level on
            the first half of the profile and the maximum level of the second
            half (therefore z_left is not always equal to z_right)


    Parameters
    ----------
    geometry_file : str
        Geometry file path + name
    mascaret_wking : str
        Mascaret working directory path + name
    inflow : float
        Inflow discharge in m3/s
    K : float
        Strickler coefficient in m1/3/s
    dx : float
        Space step for the mesh in meters, default = 10
    normal_height : bool
        True if we use a normal condition downstream
        False if the downstream level
        is given by the user through 'dwstr_z', default = "True"
        [In a good mascaret geo file, the downstream section corresponds to
        the biggest pk]
            The hypothesis are :
            o Strickler Formula
            o The bottoms are the minimum of sections [as mascaret]
    dwstr_z : float
        Downstream level in meters if not 'normal_height'
    n_aff : int
        Number of affluents of the reach, default = 0
    aff_info : Numpy array, size = (n_aff, 2)
        [pk1, inflow1
         pk2, inflow2
         ...         ]
        where
            o pk : float
                pk where is located the affluent
            o inflow : float
                Inflow from this affluent in m3/s
    height_given : bool
        True if the user gives a heights file, False otherwise, default = False
    height_info : list, len = 7
        List of information concerning the given heights :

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
    compare_info : list, len = 4

        [file, sheet, columns, row]

        where:
            o file : str
                File path + name
            o sheet : str
                Sheet name
            o columns : list of two upper case chr
                Column names for pks and bottom elevations
            o row : int
                Starting row
    outputs : list, len = 5

        [output_path, geo_output_name, excel_output_name, dy_wall, precision]

        where :
            o output_path : str
                Path for files generated (.geo and excel),
                default = 'geometry_file_path'
            o geo_output_name : str
                Name for the generated geometry file (.geo),
                default = "new_geo.geo"
            o excel_output_name : str
                Name for the generated excel file, default = "results.xlsx"
            o dy_wall : float
                Offset for not-that-vertical side walls [m], default = 0
            o precision : int
                Round values to 10^(-'precision') in geometry file

    Returns
    -------
    None.

    """
    # === IMPORT GEOMETRY DATA ===
    reach, n_sections, pks = import_geometry(geometry_file)
    geometry_path, geometry_file_name = os.path.split(geometry_file)

    # === DEZIP INFORMATION ===
    # Outputs
    [output_path, geo_output_name, excel_output_name, dy_wall, precision] = \
        outputs

    # Heights
    [height_file_path, height_file_name,
     height_format,
     sheet_name_h, column_name_h, row_start_h,
     number_of_columns] = height_info

    # Plot parameters
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    colors_sect = pl.cm.jet(np.linspace(0, 1, n_sections))  # Sections colormap
    plot_info_sect = [plot_display, plot_dir, PF_to_display,
                      colors_sect, font_size, font_size_title, marker]

    # Mascaret working directory
    create_mascaret_directory(mascaret_wking)

    # The geometry file
    copy_geo = os.path.join(mascaret_wking, geometry_file_name)
    # Where we are gonna copy the geometry
    copy_geometry_file(copy_geo, geometry_file)  # We copy
    reach, n_sections, pks = import_geometry(copy_geo)  # Load that geo

    # Boundary conditions files
    create_boundary_files(mascaret_wking, inflow,
                          normal_height, reach, dwstr_z, K,
                          n_aff, aff_info)

    # Xcas file
    generation_xcas(mascaret_wking,
                    [min(pks), max(pks)], K, geometry_file_name,
                    n_sections, dx, n_aff, aff_info)

    # Mascaret files
    study_files = generate_study_files(
        geometry_file_name, mascaret_wking, n_aff)

    check_study_files_existence(study_files)

    # Mascaret run
    z_water, z_bottom, \
        wet_area, h_water, x_mesh = run_mascaret_permanent(study_files,
                                                           n_sections)

    # Visualization of bottom and water surface on the mesh
    visualize_bottom_water(plot_info, x_mesh, z_bottom, z_water)
    visualize_wet_area(plot_info, x_mesh, wet_area)

    # Deduce the simplified geometry parameters
    widths = wet_area / h_water
    bottom = z_water - h_water

    # Results post treatment
    bottom = np.interp(pks, x_mesh, bottom)  # Remove the mesh refinement
    widths = np.interp(pks, x_mesh, widths)  # to keep only original pks

    # Get the maximal elevation for the simplified geometry
    z_max, heights = import_or_find_zmax(height_given, reach, height_info)
    # We update the z_max value if it were maximal water height
    z_max = update_z_max(height_given, height_format, z_max,
                         heights, bottom)

    # === PLOT TO COMPARE EXCEL RESULTS WITH OURS (can be VisuProfils)
    compare_with_VisuProfils(plot_info, compare_info, pks, bottom)

    # Save geometry parameters into excel
    ouput_file = os.path.join(output_path, excel_output_name)
    save_results_excel(ouput_file, pks, widths, bottom)

    # Save geometry into geo file
    geo_output = os.path.join(output_path, geo_output_name)
    new_reach = save_new_geo(geo_output, copy_geo,
                             widths, bottom, z_max, dy_wall, precision)

    # VISUALIZATION of previous and new geometry (3D plot)
    visualization_geo_3d(plot_info_sect, reach, new_reach)


def lets_run_again(geometry_file,
                 mascaret_wking, inflow, K, dx,
                 normal_height, dwstr_z,
                 n_aff, aff_info,
              plot_info):
    """
    Run a new mascaret (permanent SARAP) run on a given geometry
    Parameters used for the run are the same as method Hydro's

    Parameters
    ----------
    geometry_file : str
        Geometry file path + name
    mascaret_wking : str
        Mascaret working directory path + name
    inflow : float
        Inflow discharge in m3/s
    K : float
        Strickler coefficient in m1/3/s
    dx : float
        Space step for the mesh in meters, default = 10
    normal_height : bool
        True if we use a normal condition downstream
        False if the downstream level
        is given by the user through 'dwstr_z', default = "True"
        [In a good mascaret geo file, the downstream section corresponds to
        the biggest pk]
            The hypothesis are :
            o Strickler Formula
            o The bottoms are the minimum of sections [as mascaret]
    dwstr_z : float
        Downstream level in meters if not 'normal_height'
    n_aff : int
        Number of affluents of the reach, default = 0
    aff_info : Numpy array, size = (n_aff, 2)
        [pk1, inflow1
         pk2, inflow2
         ...         ]
        where
            o pk : float
                pk where is located the affluent
            o inflow : float
                Inflow from this affluent in m3/s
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
    None.
    """
    geometry_path, geometry_name = os.path.split(geometry_file)

    # Mascaret working directory
    create_mascaret_directory(mascaret_wking)

    # The geometry file
    copy_geo = os.path.join(mascaret_wking, geometry_name)
    # Where we are gonna copy the geometry
    copy_geometry_file(copy_geo, geometry_file)  # We copy
    reach, n_sections, pks = import_geometry(copy_geo)  # Load that geo

    # Boundary conditions files
    create_boundary_files(mascaret_wking, inflow,
                          normal_height, reach, dwstr_z, K,
                          n_aff, aff_info)

    # Xcas file
    generation_xcas(mascaret_wking,
                    [min(pks), max(pks)], K, geometry_name,
                    n_sections, dx, n_aff, aff_info)

    # Mascaret files
    study_files = generate_study_files(
        geometry_name, mascaret_wking, n_aff)

    check_study_files_existence(study_files)

    # Mascaret run
    z_water, z_bottom, \
    wet_area, h_water, x_mesh = run_mascaret_permanent(study_files,
                                                       n_sections)

    # Visualization of bottom and water surface on the mesh
    visualize_bottom_water(plot_info, x_mesh, z_bottom, z_water)
    visualize_wet_area(plot_info, x_mesh, wet_area)

