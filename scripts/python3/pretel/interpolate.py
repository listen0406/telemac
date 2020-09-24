#!/usr/bin/env python3
"""
Functions to interpolation bathymetry into a file
"""
from os import path
from data_manip.extraction.telemac_file import TelemacFile
from pretel.interpolator import Interp2D, Interp2DChunk
import numpy as np

def interpolate_data_on_2d_mesh(geo_file, data_file,\
                                varname='BOTTOM',\
                                varunit='M',\
                                kind='nearest',\
                                delimiter=' ',\
                                shift_x=0., shift_y=0.,\
                                polyline=None,\
                                mmap=False,\
                                chunk=False,\
                                px=None, py=None, pe=0.25,\
                                **kwargs):
    """
    Interpolate data on triangular mesh and update result file

    @param geo_file (str) geom file
    @param data_file (str) bathy xyz file
    @param varname (str) name of the variable to interpolate
    @param varunit (str) unit of the variable to interpolate
    @param kind (str) kind of interpolation method. Can be:
        - 'nearest'
        - 'linear'
        - 'cubic'
    (default: 'nearest')
    @param delimiter (str) delimiter in data file
    @param shift_x (float) translation of mesh coordonate on the x axis 
    (default: 0.)
    @param shift_y (float) translation of mesh coordonate on the y axis 
    (default: 0.)
    @param polyline (np.array of shape (n,2)) x,y coordonates of points
    composing the polyline
    @param mmap (float)
    @param chunk (bool) interpolation by chunk (default=False)
    @param px (int or None) Number of partitions in x-direction. If None,
    a default is calculated according to the number of blockpts
    @param py (int or None) Number of partitions in y-direction. If None,
    a default is calculated according to the number of blockpts.
    @param pe (float) Proportion of block length to overlap on other blocks.
    For example, if pe=0.25, the block will be extended 25% on both the
    left and right sides of px to overlap on successive blocks.
    """
    # Load mesh
    res = TelemacFile(geo_file, access='rw')

    # Mesh coordonate on which to interpolate data
    if polyline is not None:
        coord_x = res.tri.x + shift_x
        coord_y = res.tri.y + shift_y
        points = np.column_stack((coord_x, coord_y))
        inside = points_in_poly(points, polyline)
        coord_x = coord_x[inside]
        coord_y = coord_y[inside]
    else:
        coord_x = res.tri.x + shift_x
        coord_y = res.tri.y + shift_y

    # Load data as xyz
    if mmap:
        if path.exists(data_file+"xyz.npy"):
            xyz = np.loadtxt(data_file, delimiter=delimiter)
            np.save(data_file+"xyz.npy", xyz)
            del xyz
        xyz = np.load(data_file+"xyz.npy", mmap_mode='r')
    else:
        xyz = np.loadtxt(data_file, delimiter=delimiter)

    # Interpolator
    if chunk:
        interp = Interp2DChunk(xyz, kind=kind, \
                               px=px, py=py, pe=pe, **kwargs)
    else:
        interp = Interp2D(xyz, kind=kind, **kwargs)

    data = interp(coord_x, coord_y)

    # Interpolate data on mesh
    if polyline is not None:
        data_full = res.get_data_value(varname, -1)
        data_full[inside] = data
    else:
        data_full = data

    # Add data to geom file
    res.add_data(varname, varunit, 0, 0, False, data_full)
    res.close()


def set_data_value_on_2d_mesh(geo_file, value,
                              func=None,\
                              varname='BOTTOM',\
                              varunit='M',\
                              polyline=None,
                              loc="inside"):
    """
    Set data value on triangular mesh and update result file

    @param geo_file (str) geom file
    @param value (float) value to set
    @param func (func) function of that takes x, y corrdonates as arguments
    if not None, the value is replace by the function of x, y
    @param varname (str) name of the variable to interpolate
    @param varunit (str) unit of the variable to interpolate
    @param polyline (np.array of shape (n,2)) x,y coordonates of points
    composing the polyline
    @param loc (str) where to set value relatively to polyline, can be
        - "inside" (default)
        - "outside"
    """
    # Load mesh
    res = TelemacFile(geo_file, access='rw')

    # Mesh coordonate on which to set value
    if polyline is not None:
        points = np.column_stack((res.tri.x, res.tri.y))
        inside = points_in_poly(points, polyline)

        if loc =="inside":
            inloc = inside
        elif loc =="outside":
            inloc = np.logical_not(inside)

        coord_x = res.tri.x[inloc]
        coord_y = res.tri.y[inloc]
    else:
        coord_x = res.tri.x
        coord_y = res.tri.y

    # Set value
    if func is not None:
        data = func(coord_x, coord_y)
    else:
        data = np.ones(coord_x.shape[0])*value

    if polyline is not None:
        data_full = res.get_data_value(varname, -1)
        data_full[inloc] = data
    else:
        data_full = data

    # Add data to geom file
    res.add_data(varname, varunit, 0, 0, False, data_full)
    res.close()


def points_in_poly(points, polyline):
    """ 
    Test if points are in polyline using matplotlib path

    @param points (np.array of shape (n,2)) contains x,y coordonates of points
    @param polyline (np.array of shape (m,2)) contains x,y coordonates of
    points in the polyline
    @ return inside_poly (list of bool of shape (n)) true if point is in polyline
    """
    from matplotlib.path import Path
    poly_path = Path(polyline)
    inside_poly = poly_path.contains_points(points)
    return inside_poly
