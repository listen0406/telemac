"""
Created on Thu Mar  4 09:32:02 2021

@author: Lucie Mesquita, EDF

Script to generate simplified geometries (rectangular) from a real geometry

To transform each section into a rectangular one, two methods are implemented :

    1. Geometrical method :
        > the width is given by the user (default = VisuProfils data)
        > the bottom level is determined as the minimum of the moving average
        along this width for each section
        > the level of the side walls can either be:
            1. given by the user (water level or elevation, distinct or the
                                  same on both sides)
            2. calculated directly from the geometry as the maximum level on
            the first half of the profile and the maximum level of the second
            half (therefore z_left is not always equal to z_right)

    2. Hydrological method : a permanent mascaret model is ran on the geometry
    (results = the wet area, the average depth and the free surface level)
        > the width is taken as the wet area/h_water
        > the bottom level is taken as z_water - h_water
        > the level of the side walls is the same as in the geometrical method

Parameters
----------
geometry_file_path : str
    Path for the geometry file directory
geometry_file_name : str
    Name of the geometry file (.geo)
choice_of_method : {"Geo","Hydro"}
    Method used (see above summary)

METHOD GEO
width_file_path : str
    Path for the widths file directory (should be where VisuProfils is)
width_file_name : str
    Name of the widths file (should be the VisuProfils name)

METHOD HYDRO
inflow : float
    Inflow discharge in m3/s
K : float
    Strickler coefficient in m1/3/s

======= OPTIONAL ========
output_path : str
    Path for files generated (.geo and excel), default = 'geometry_file_path'
geo_output_name : str
    Name for the generated geometry file (.geo), default = "new_geo.geo"
excel_output_name : str
    Name for the generated excel file, default = "results.xlsx"
dy_wall : float
    Offset for not-that-vertical side walls [m], default = 0
precision : int
    Round values to 10^(-'precision') in geometry file, default = 2
    NB : In order to avoid problem with mascaret exportation in .lig,
    the pks values are usually rounded to 1 cm
run_again : bool
    True to run a new mascaret run on the geometry
    False otherwise, default = False
    NB : if True, the parameters are the ones given for the method 'Hydro'
courlis : bool
    True to generate a geoC file also
    This option requires 'layers_info', default = False

COURLIS FILE
n_layers : int
    Number of layers
layer1 : list, len = 3

    [layer_name, layer_type, layer_thickness]

    where :
        o layer_name : str
            Name of layer
        o layer_type : {"constant", "table"}
            "constant" if the thickness is constant over all sections
            "table" otherwise (requires thickness table)
        o layer_thickness : float or list
            float if 'layer_type' == "constant" in meter
            list otherwise : len = 5

                [layer_file_path, layer_file_name,
               layer_sheet, column_name, row_start]

                    where :
                        o layer_file_path : str
                            Path to the file
                        o layer_file_name : str
                            Name of the file
                        o layer_sheet : str
                            Sheet name
                        o column_name : upper case chr
                            Column name
                        o row_start : int
                            Starting row number

METHOD GEO
sheet_name_w : str
    Name of the sheet for the widths, default = "Affichage"
column_name_w : upper case chr
    Column name for the widths, default = "N"
row_start_w : int
    Starting row for the widths data (no headings), default = 3
height_given : bool
    True if the user gives a heights file, False otherwise, default = False
height_format : {"level", "water"}
    "Level" if it is maximal elevation and "water" if it is maximal water depth
height_file_path : str
    Path for the heights file directory, default = 'geometry_file_path'
height_file_name : str
    Name for the generated geometry file (.geo), default = "heights.xlsx"
sheet_name_h : str
    Name of the sheet for the heights, default = "Sheet1"
column_name_h : upper case chr,
    Column name for the heights, default = "A"
row_start_h : int
    x_lim for the widths data, default = 2
number_of_columns : {1,2}
    Number of columns for the widths, default = 1
dy : float
    Space step for the interpolation of sections, default = 1m

METHOD HYDRO
mascaret_wking_path : str
    Path for the mascaret working directory, default = 'geometry_file_path'
mascaret_wking_name : str
    Name of the mascaret working directory, default = "mascaret"
normal_height : bool
    True if we use a normal condition downstream, False if the downstream level
    is given by the user through 'dwstr_z', default = "True"
dwstr_z : float
    Downstream level in meters if not 'normal_height'
n_aff : int
    Number of affluents of the reach, default = 0
aff_infos : Numpy array, size = (n_aff, 2)
    [pk1, inflow1
     pk2, inflow2
     ...         ]
    where
        o pk : float
            pk where is located the affluent
        o inflow : float
            Inflow from this affluent in m3/s
dx : float
    Spacestep for the mesh in meters, default = 10

PLOTS
plot_display : bool
    True to display the checking plots, default = False
    Plots saved anyway : > 3d plot of geometries (Figure 3)
                        > Bottom and water levels in Mascaret runs (Figure 4)
                        > Wet area in Mascaret run (Figure 5)
    Plots if True : > Interpolated profile of 'PF_to_display' (Figure 1)
                    > Longitudinal profile comparison with 'VisuProfil' or
                    'compare_info' (Figure 2)
plot_dir : str
    Directory to save plots
PF_to_display : int
    Number of the section we want to check, default = 1
font_size : float
    Figure font size, default = 10
font_size_title : float,
    Figure title font size, default = 30
marker : float
    Figure marker size, default = 8
VisuProfil, compare_info : lists, len = 4
        Information on excel files to compare longitudinal profiles
        VisuProfil is for 'Geo' method and compare_info for 'Hydro'
        By default: VisuProfil = compare_info

        [file, sheet, columns, row]

        where:
            o file : str
                File path + name, default : same as width file
            o sheet : str
                Sheet name, default = 'Plong'
            o columns : list of two upper case chr
                Column names for pks and bottom elevations, default = ['Q','S']
            o row : int
                Starting row, default = 2

Warnings
--------
Only one reach per geometry
The widths column must have the same number of rows as the number of sections

Notes
-----
The geometry file (.geo) can be created by VisuProfils or PreCourlis
It is possible to have asymmetric walls by giving 2 columns in the heights file
and setting 'number_of_columns' to 2 (the order is left wall, right wall)
The excel file contains 4 columns:
    o Profiles ID
    o Profiles PK
    o Profiles width
    o Profiles bottom level
Interpolation of the profiles for the geometrical method is made for dy=1m for
convenience
"""

# =============== Libraries ===============
# System handle
import os.path  # files path

import numpy as np

import matplotlib.pylab as pl
import matplotlib.pyplot as plt

# My functions
from auto_geo.methods import method_geo, method_hydro, lets_run_again
from auto_geo.courlis import get_thickness
from auto_geo.geometries import import_geometry
from auto_geo.save_results import create_geoC_file

# ============================= USER INPUTS ==================================
# ================================ FILES =====================================
# === Geometry location [.geo file]
geometry_file_path = os.path.join('/home', 'e30181',  # File location
                                  'PYTHOON', 'courlis_on_stage',
                                  'geo_generation', 'Example',
                                  'StSauv')
geometry_file_name = '2014_c.geo'  # File name (don't forget .geo if there is)

# === Output location [.geo and excel files]
output_path = geometry_file_path  # Location of the output files
geo_output_name = 'new_geo.geo'  # Do not forget .geo
excel_output_name = 'results.xlsx'  # Do not forget the extension (.xlsx)
dy_wall = 0.  # Difference between top and bottom of vertical walls [m]
precision = 2  # Geometry rounded to 10^(-precision) values

# === Mascaret working directory (Method Hydro)
mascaret_wking_path = geometry_file_path  # Directory path
mascaret_wking_name = "mascaret"  # Directory name

# ==== Choice of method =======================================================
# "Geo" or "Hydro"
method = "Geo"

run_again = False  # Run mascaret on output geometry
courlis = True  # Export a geoC file

# ============================= METHOD 1 INPUTS ================================
# 1. Widths file
width_file_path = geometry_file_path  # File path
width_file_name = 'visuprofils_test.xlsm'   # File name
sheet_name_w = 'Affichage'  # Sheet name (VisuProfils = 'Affichage')
column_name_w = 'N'  # Column name (VisuProfils = 'N')
row_start_w = 3  # Starting row (VisuProfils = '3')

# 2. Height
# The maximum level is either taken directly on the geometry or given by the
# user in an excel file (water height or z max)
# When taken directly, we suppose the levees are NOT on the same half profile
# meaning we take the max on the first half and the max on the second half
height_given = False  # False if it is not given by the user, True otherwise

# OPTIONAL (height_given = True)
height_format = "level"
# "water" for water level and "level" for maximum z directly
height_file_path = geometry_file_path  # File path
height_file_name = 'height.xlsx'  # File name
sheet_name_h = 'Sheet1'  # Sheet name
column_name_h = 'A'  # Column name (the first one)
row_start_h = 2  # x_lim of heights values (no heading)
number_of_columns = 2  # Put 2 if you have two columns:
#                      "Left zmax" "Right zmax"
#                       and 1 if you have only one value per section (zL=zR)
dy = 1  # Spatial step for the profiles interpolation [m] (default = 1m)

# ============================= METHOD 2 INPUTS ===============================
inflow = 264.9  # Inflow discharge in m3/s
normal_height = False  # True if we use a normal condition downstream
# False if we use a downstream level given by the user
dwstr_z = 632.92  # Downstream level in m if not normal_height
K = 30  # Strickler coefficient
n_aff = 1  # Number of affluent
aff_info = np.array([[-2445.47, 18.15]])
dx = 10  # Mesh size in meter

# ===================== Courlis layers ===========================
n_layers = 3  # Number of layers
# Layer 1 : constant layer
layer1 = ['Vase', "constant", 0]
# Layer 2 : non constant layer --> requires excel data for thickness per profile
layer_file_path = height_file_path
layer_file_name = height_file_name
layer_sheet = sheet_name_h
column_name = 'C'
row_start = 2
layer_file = [layer_file_path, layer_file_name,
               layer_sheet, column_name, row_start]
layer2 = ['Sable', "table", layer_file]
# Layer 3
column_name = 'D'
row_start = 2
layer_file = [layer_file_path, layer_file_name,
               layer_sheet, column_name, row_start]
layer3 = ['Fond fixe', "table", layer_file]

layers = [layer1, layer2, layer3]  # Concatenate info
# ========================= PLOTS CUSTOMIZATION ==============================
plot_display = False
PF_to_display = 19  # PF to display for test
font_size = 10  # Plot font
font_size_title = 30
marker = 8  # Marker size

# Excel data to compare with
VisuProfil = [os.path.join(width_file_path, width_file_name),
              'Plong', ['Q', 'X'], 2]  # default is Q S
compare_info = VisuProfil  # Only if 'plot_display'

# Plot directory
plot_dir = os.path.join(geometry_file_path, 'temp')

# ============================================================================
# ============================================================================
if not os.path.exists(plot_dir):  # Creation of the directory for plots
    os.mkdir(plot_dir)

colors = pl.cm.Set1(np.linspace(0, 1, 9))  # colors from colormap set1

# Concatenate the information above
widths_info = [width_file_path, width_file_name,
               sheet_name_w, column_name_w, row_start_w]
height_info = [height_file_path, height_file_name,
               height_format,
               sheet_name_h, column_name_h, row_start_h,
               number_of_columns]
outputs = [output_path, geo_output_name, excel_output_name, dy_wall, precision]
plot_info = [plot_display, plot_dir, PF_to_display,
             colors, font_size, font_size_title, marker]

# ======================= CONSOLE PRINT =========================

print('Simplified geometry by method : ' + method + '\n')
print('Geometry : ' + geometry_file_name + '\n')
print(f'{n_aff} affluent(s) \n')
if height_given:
    if height_format == "water":
        formatt = "maximal water depth"
    else:
        formatt = "maximal elevation"
    print(f'Side walls elevation are given as {formatt} in ' +
          height_file_name + '\n')
    if number_of_columns == 2:
        print('NB: Asymmetric walls \n')
else:
    print('Automatic side walls elevation \n')
if method == "Hydro":
    if normal_height:
        print("Automatic downstream condition \n")
    else:
        print(f"Downstream elevation is set to {dwstr_z}m \n")
print("Let's go ! \n")

# ============================================================================
#                                 PROGRAM
# ============================================================================
# The geometry file
geometry_file = os.path.join(geometry_file_path, geometry_file_name)
# ================================ Method 1 ==================================
if method == "Geo":
    method_geo(geometry_file, widths_info,
               height_given, height_info, dy,
               plot_info, VisuProfil, outputs)
    print('Geometrical transformation is done')
# ================================ Method 2 ==================================
elif method == "Hydro":
    # Mascaret working directory
    mascaret_wking = os.path.join(mascaret_wking_path,
                                  mascaret_wking_name)

    method_hydro(geometry_file,
                 mascaret_wking, inflow, K, dx,
                 normal_height, dwstr_z,
                 n_aff, aff_info,
                 height_given, height_info,
                 plot_info, compare_info, outputs)
    print('Hydrological transformation is done')
new_geo_file = os.path.join(output_path, geo_output_name)
if run_again:
    if method == 'Geo':
        # Mascaret working directory
        mascaret_wking = os.path.join(mascaret_wking_path,
                                      mascaret_wking_name)
    lets_run_again(new_geo_file, mascaret_wking, inflow, K, dx,
                   normal_height, dwstr_z, n_aff, aff_info, plot_info)
if courlis:
    reach, n_sections, pks = import_geometry(new_geo_file)
    layers = get_thickness(n_layers, layers, n_sections)
    create_geoC_file(new_geo_file, n_layers, layers)
    print('Courlis geometry exported')
if plot_display:
    plt.show()
print('---- END OF PROGRAM ----')
