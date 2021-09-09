"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Visualization of results
"""
# =============== Libraries ===============
import os.path  # files path

import numpy as np

# Plots
import matplotlib.pyplot as plt

# Time for plots name
from datetime import datetime

# Our functions
from auto_geo.geometries import get_profiles
from auto_geo.data_manipulation import load_data_excel


# =========================================


def compare_with_VisuProfils(plot_info, VisuProfil, pks, bottom):
    """
    Compare our results with VisuProfils 'Plong' sheet
    It is also used to compare with any excel file described in 'VisuProfil'
    The numbering on the plot corresponds to 'VisuProfil' order

    Parameters
    ----------
    plot_info : list, len = 7
        [plot_display, plot_dir, PF_to_display,
                 colors, font_size, font_size_title, marker]
       where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o plot_dir : str
                Directory to save the plots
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
                VisuProfil file path + name
            o sheet : str
                Sheet name
            o columns : list of two upper case chr
                Column names for pks and bottom elevations
            o row : int
                Starting row
    pks : Numpy array
        Pk for each section in 'reach'
    bottom : Numpy array
        Bottom elevations

    Returns
    -------
    None.

    """
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    if plot_display:
        [file, sheet, columns, row] = VisuProfil
        n_sections = len(bottom)
        visuprofils_x = load_data_excel(file, sheet, columns[0],
                                        row, 1, n_sections)
        visuprofils_z = load_data_excel(file, sheet,
                                        columns[1], row, 1,
                                        n_sections)

        compa_visu = plt.figure(2, (15, 6))  # a new figure window
        ax = compa_visu.add_subplot(1, 1, 1)
        ax.plot(pks, bottom, '-x', color=colors[0], label='Python',
                ms=marker)
        for i in range(n_sections):
            ax.annotate('PF' + str(i + 1), xy=(visuprofils_x[i],
                                               visuprofils_z[i]),
                        ha='center', va='bottom',
                        xytext=(0, 5), textcoords='offset points',
                        fontsize=font_size, rotation=45)
        ax.plot(visuprofils_x, visuprofils_z, '--+',
                color=colors[1], label='VisuProfils')
        # Nice plot
        ax.set_xlabel("Pk [m]")
        ax.set_ylabel("Bottom elevation [m]")
        ax.set_title("Longitudinal profile of bottom level",
                     fontsize=font_size_title)
        plt.rcParams.update({'font.size': font_size})
        # Grid parameters
        plt.grid(b=True, which='major', color='#666666', linestyle='-',
                 alpha=0.4)
        plt.minorticks_on()
        plt.grid(b=True, which='minor', color='#999999', linestyle='-',
                 alpha=0.2)
        ax.legend(fontsize=font_size + 2)
        now = datetime.now()
        time = now.strftime("%H_%M_%S_%d%b%Y")
        filename = 'visuprofils_{0}.png'.format(time)
        plt.savefig(os.path.join(plot_dir, filename))


def visualization_geo_3d(plot_info, old_reach, new_reach):
    """
    Visualization of the geometries in a 3d plot

    Parameters
    ----------
    plot_info : list, len = 7
        [plot_display, plot_dir, PF_to_display,
                 colors, font_size, font_size_title, marker]
       where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o plot_dir : str
                Directory to save the plots
            o PF_to_display : int
                Number of the section we want to check
            o font_size : float
                Figure font size, default = 10
            o font_size_title : float,
                Figure title font size, default = 30
            o marker : float
                Figure marker size, default = 8
    old_reach, new_reach : Reach class
        The two geometries to compare

    Returns
    -------
    None.

    """
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info

    plot3d = plt.figure(3, (30, 12))

    # Old geometry
    ax = plot3d.add_subplot(1, 2, 1, projection='3d')
    n_sections = old_reach.nsections
    for i_sect in range(n_sections):
        section = old_reach.sections[i_sect + 1]
        ax.plot(section.y - section.y[0], section.z, zs=section.pk,
                zdir='y', c=colors[i_sect])
        ax.set_xlabel("Y [m]")
    ax.set_ylabel("Pks [m]")
    ax.set_zlabel("Elevation [m]")
    ax.set_title("Original geometry", fontsize=font_size_title)
    plt.rcParams.update({'font.size': font_size})
    # Grid parameters
    plt.grid(b=True, which='major', color='#666666', linestyle='-',
             alpha=0.4)
    plt.minorticks_on()
    plt.grid(b=True, which='minor', color='#999999', linestyle='-',
             alpha=0.2)
    x_limits = ax.get_xlim()
    y_limits = ax.get_ylim()

    # New geometry
    n_sections = new_reach.nsections
    ax = plot3d.add_subplot(1, 2, 2, projection='3d')
    for i_sect in range(n_sections):
        section = new_reach.sections[i_sect + 1]
        ax.plot(section.y, section.z, zs=section.pk, zdir='y',
                c=colors[i_sect], label='PF' + str(i_sect + 1))
    ax.set_xlabel("Y [m]")
    ax.set_xlim(x_limits)
    ax.set_ylabel("Pks [m]")
    ax.set_ylim(y_limits)
    ax.set_zlabel("Elevation [m]")
    ax.set_title("Simplified geometry", fontsize=font_size_title)
    plt.rcParams.update({'font.size': font_size})
    # Grid parameters
    plt.grid(b=True, which='major', color='#666666', linestyle='-',
             alpha=0.4)
    plt.minorticks_on()
    plt.grid(b=True, which='minor', color='#999999', linestyle='-',
             alpha=0.2)
    plot3d.tight_layout()
    # ax.legend(fontsize=font_size + 2)
    now = datetime.now()
    time = now.strftime("%H_%M_%S_%d%b%Y")
    filename = 'geo3d_{0}.png'.format(time)
    plt.savefig(os.path.join(plot_dir, filename))


def visualize_bottom_water(plot_info, pks, z_bottom, z_water):
    """
    Plot of the bottom and free surface levels along the x-axis

    Parameters
    ----------
    plot_info : list, len = 7
        [plot_display, plot_dir, PF_to_display,
                 colors, font_size, font_size_title, marker]
       where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o plot_dir : str
                Directory to save the plots
            o PF_to_display : int
                Number of the section we want to check
            o font_size : float
                Figure font size, default = 10
            o font_size_title : float,
                Figure title font size, default = 30
            o marker : float
                Figure marker size, default = 8
    pks : Numpy array
        Pk for each section
    z_bottom : Numpy array
        Bottom elevation
    z_water : Numpy array
        Water elevation

    Returns
    -------
    None.

    """
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    visu_calcul = plt.figure(4, (15, 6))  # a new figure window
    ax = visu_calcul.add_subplot(1, 1, 1)
    ax.plot(pks, z_bottom, label='Bottom')
    ax.plot(pks, z_water, label='Water')
    # Nice plot
    ax.set_xlabel("Pk [m]")
    ax.set_ylabel("Elevation [m]")
    ax.set_title("Mascaret run",
                 fontsize=font_size_title)
    plt.rcParams.update({'font.size': font_size})
    # Grid parameters
    plt.grid(b=True, which='major', linestyle='-', color='#666666',
             alpha=0.4)
    plt.minorticks_on()
    plt.grid(b=True, which='minor', color='#999999', linestyle='-',
             alpha=0.2)
    ax.legend(fontsize=font_size + 2)
    now = datetime.now()
    time = now.strftime("%H_%M_%S_%d%b%Y")
    filename = 'mascaret_{0}.png'.format(time)
    plt.savefig(os.path.join(plot_dir, filename))


def visualize_interpolation(reach, i_sect, interpolated_profile,
                            height_given, height_format, plot_info, z_max):
    """
    Plot of the original profile (in 'reach') and its interpolation
    If the maximal levels are known, they are also plotted

    Parameters
    ----------
    reach : Reach class
        Reach
    i_sect : int
        Index of sections. PF = 'i_sect' + 1
    interpolated_profile : Numpy array
        Matrix for interpolated profile [y; z]
    height_given : bool
        True if the user gives a heights file, False otherwise, default = False
    height_format : {"level", "water"}
        "Level" if it is maximal elevation
        "water" if it is maximal water depth
    plot_info : list, len = 7
        [plot_display, plot_dir, PF_to_display,
                 colors, font_size, font_size_title, marker]
       where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o plot_dir : str
                Directory to save the plots
            o PF_to_display : int
                Number of the section we want to check
            o font_size : float
                Figure font size, default = 10
            o font_size_title : float,
                Figure title font size, default = 30
            o marker : float
                Figure marker size, default = 8
    z_max : numpy array, size = (reach.nsections, 2)
        Maximum elevation on left and right side (in that order)

    Returns
    -------
    None.

    """

    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    if plot_display:
        if i_sect == PF_to_display - 1:
            y_values, z_values = get_profiles(reach, i_sect)
            sect_view = plt.figure(1, (10, 6))  # a new figure window
            ax = sect_view.add_subplot(1, 1, 1)
            ax.plot(y_values, z_values, '-+',
                    color=colors[0], label='Bathy', markersize=marker)
            ax.plot(interpolated_profile[:, 0], interpolated_profile[:, 1],
                    'x--', color=colors[1], label='interp', markersize=marker)
            if not (height_given and height_format == "water"):
                # Because if it was "water given", we would not have z_max yet
                y_limits = ax.get_xlim()
                mid = np.average(y_limits)
                left_max = z_max[i_sect, 0]
                ax.plot([y_limits[0], mid], [left_max, left_max],
                        '--', color=colors[2],
                        label='Left max')
                right_max = z_max[i_sect, 1]
                ax.plot([mid, y_limits[-1]], [right_max, right_max],
                        '--', color=colors[3],
                        label='Right max')
                ax.set_xlim(y_limits)
            ax.set_xlabel("y [m]")
            ax.set_ylabel("z [m]")
            ax.set_title(f"Interpolated profile {i_sect + 1}",
                         fontsize=font_size_title)
            plt.rcParams.update({'font.size': font_size})
            # Grid parameters
            plt.grid(b=True, which='major', color='#666666',
                     linestyle='-', alpha=0.4)
            plt.minorticks_on()
            plt.grid(b=True, which='minor', color='#999999',
                     linestyle='-', alpha=0.2)
            ax.legend(fontsize=font_size + 2)
            now = datetime.now()
            time = now.strftime("%H_%M_%S_%d%b%Y")
            filename = f'section{PF_to_display}_' + time + '.png'
            plt.savefig(os.path.join(plot_dir, filename))


def visualize_wet_area(plot_info, pks, wet_area):
    """
    Plot of the wet area along the x-axis

    Parameters
    ----------
    plot_info : list, len = 7
        [plot_display, plot_dir, PF_to_display,
                 colors, font_size, font_size_title, marker]
       where:
            o plot_display : bool,
                True to display the checking plots, default = False
            o plot_dir : str
                Directory to save the plots
            o PF_to_display : int
                Number of the section we want to check
            o font_size : float
                Figure font size, default = 10
            o font_size_title : float,
                Figure title font size, default = 30
            o marker : float
                Figure marker size, default = 8
    pks : Numpy array
        Pk for each section
    wet_area : Numpy array
        Wet areas

    Returns
    -------
    None.

    """
    [plot_display, plot_dir, PF_to_display,
     colors, font_size, font_size_title, marker] = plot_info
    areas = plt.figure(6, (15, 6))  # a new figure window
    ax = areas.add_subplot(1, 1, 1)
    ax.plot(pks, wet_area)
    # Nice plot
    ax.set_xlabel("Pk [m]")
    ax.set_ylabel("Wet area [m2]")
    ax.set_title("Wet area",
                 fontsize=font_size_title)
    plt.rcParams.update({'font.size': font_size})
    # Grid parameters
    plt.grid(b=True, which='major', linestyle='-', color='#666666',
             alpha=0.4)
    plt.minorticks_on()
    plt.grid(b=True, which='minor', color='#999999', linestyle='-',
             alpha=0.2)
    now = datetime.now()
    time = now.strftime("%H_%M_%S_%d%b%Y")
    filename = 'mascaret_area_{0}.png'.format(time)
    plt.savefig(os.path.join(plot_dir, filename))
