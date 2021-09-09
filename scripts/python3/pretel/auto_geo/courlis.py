"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Courlis file handling
"""
# =============== Libraries ===============
# System handle
import os.path  # files path

import numpy as np
from auto_geo.data_manipulation import load_data_excel


def get_thickness(n_layers, layers, n_sections):
    """
    Returns
    Parameters
    ----------
    n_layers : int
        Number of layers
    layers : list (len = n_layers ) of list (len = 3) such as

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
    n_sections: int
        Number of sections in geometry

    Returns
    -------
    output_layers : list, len = 3*n_layers

        [name, type, thickness,
        name, type, thickness, ...]

        where:
            o name : str
                Layer name
            o type : {"constant","table"}
                Thickness type
            o thickness : float or list of values
                Thickness values
    """
    output_layers = []
    for i in range(n_layers):
        layer = layers[i]
        name = layer[0]
        layer_type = layer[1]
        thickness = layer[2]
        output_layers.append(name)
        output_layers.append(layer_type)
        if layer_type == "table":
            [layer_file_path, layer_file_name,
             layer_sheet, column_name, row_start] = thickness
            file = os.path.join(layer_file_path, layer_file_name)
            thickness_table = load_data_excel(file, layer_sheet, column_name,
                                              row_start, 1,
                                              n_sections)
            output_layers.append(thickness_table)
        else:
            output_layers.append(thickness)
    return output_layers
