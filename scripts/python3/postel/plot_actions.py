#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief Function for plot.py
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
from os import path
from data_manip.extraction.telemac_file import TelemacFile
from postel.plot2d import plot2d_triangle_mesh, plot2d_annotate_bnd,\
                plot2d_annotate_liq_bnd, plot2d_scalar_map
from utils.exceptions import TelemacException
import matplotlib.pyplot as plt

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

def var_parser(subparser):
    """
    Defines options for var action

    @param subparser (ArgumentParser) The subparser

    @returns the update subparser
    """
    parser = subparser.add_parser('var',\
            help='Plaot a scalar map for a given variable and time/record')

    parser.add_argument("input_file", default=None, \
        help="Name of the input file extension also defines the input format")
    # Options to save the file instead of displaying it
    parser.add_argument(
        "-f", "--figure-name",
        dest="fig_name", default="",
        help="If given the figure will be saved in fig_name instead "\
             "of beeing displayed")

    parser.add_argument(
        "-v", "--var",
        dest="var", default="",
        help="Name of the variable to display")
    parser.add_argument(
        "-r", "--record",
        dest="record", type=int, default=0,
        help="Record to display (If -1 is given will return the last one)")
    parser.add_argument(
        "-t", "--time",
        dest="time", type=float, default=-1.0,
        help="Time to display (will take the closest record)")
    parser.add_argument(
        "--mesh", action="store_true",
        dest="mesh", default=False,
        help="Adds the mesh to the display")

    return subparser

def var_plot(input_file, var, record, time, mesh, fig_name):
    """
    Plot a scalar map for the given variable and time record
    """
    res = TelemacFile(input_file)

    # If time is positive searched for record
    if time >= 0.0:
        rrecord = res.get_time_record(time)
        ttime = time
    else:
        rrecord = record
        ttime = res.times[record]

    if var not in res.varnames:
        raise TelemacException("{} is not in :\n{}".format(var, res.varnames))

    var_value = res.get_data_value(var, rrecord)

    fig, ax = plt.subplots(1, 1)

    if mesh:
        plot2d_triangle_mesh(ax, res.tri, x_label='X (m)', y_label='Y (m)',
                             color='k', linewidth=0.1)

    plot2d_scalar_map(fig, ax, res.tri, var_value, data_name=var)

    ax.set_title('%s:\nPlotting at time %f (record %d)'%(\
                        path.basename(input_file),
                        ttime,
                        rrecord))

    if fig_name != '':
        fig.savefig(fig_name)
    else:
        plt.show()

    plt.close(fig)
    del res

def mesh2d_parser(subparser):
    """
    Defines options for mesh2 action

    @param subparser (ArgumentParser) The subparser

    @returns the update subparser
    """
    parser = subparser.add_parser('mesh2d', \
            help='Plot a 2d mesh can add boundary or liquid boundary info')

    parser.add_argument("input_file", default=None, \
        help="Name of the input file extension also defines the input format")
    # the boundary file option
    parser.add_argument(
        "-b", "--boundary-file",
        dest="bnd_file", default="",
        help="Name of the boundary file")
    # Options to save the file instead of displaying it
    parser.add_argument(
        "-f", "--figure-name",
        dest="fig_name", default="",
        help="If given the figure will be saved in fig_name instead "\
             "of beeing displayed")


    group = parser.add_mutually_exclusive_group()
    group.add_argument(
        "--bnd", action="store_true",
        dest="bnd", default=False,
        help="Adding type of boundary for each boundary node")
    group.add_argument(
        "--liq-bnd", action="store_true",
        dest="liq_bnd", default=False,
        help="Adding number of liquid boundary for each boundary node")

    return subparser

def mesh2d_plot(input_file, bnd_file, display_bnd, display_liq_bnd, fig_name):
    """
    Plot a 2d triangular mesh with either boundary conditions or liquid
    boundary number

    @param input_file (string) File from wich to read the mesh
    @param bnd_file (string) Name of the boundary file
               (only used if display_bnd or display_liq_bnd is True)
    @param display_bnd (boolean) If True display boundary type for each
        boundary node
    @param display_liq bnd (boolean) If True display liquidi boundary number
        for each boundary node
    """
    if (display_bnd or display_liq_bnd) and bnd_file == '':
        raise TelemacException(\
                "bnd_file is mandatory if using --bnd or --liq-bnd")

    res = TelemacFile(input_file, bnd_file=bnd_file)

    fig, ax = plt.subplots(1, 1)

    # Plot mesh
    plot2d_triangle_mesh(ax, res.tri, x_label='X (m)', y_label='Y (m)',
                         color='k', linewidth=0.1)

    if display_bnd:
        bnd_info = res.get_bnd_info()
        # Add boundary info
        plot2d_annotate_bnd(ax, res.tri, bnd_info,
                            markersize=1.5, marker='o')
    elif display_liq_bnd:
        liq_bnd_info = res.get_liq_bnd_info()
        # Add liquid boundary info
        plot2d_annotate_liq_bnd(ax, res.tri, liq_bnd_info,
                                markersize=1.5, marker='x')

    ax.set_title('%s:\n2D mesh (%d triangles, %d nodes)' % (\
                        path.basename(input_file),
                        len(res.tri.triangles),
                        len(res.tri.x)))
    if fig_name != '':
        fig.savefig(fig_name)
    else:
        plt.show()

    plt.close(fig)
    del res
