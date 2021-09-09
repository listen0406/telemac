"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Calculations made on a specific section :
    > Interpolation of the profile
    > Moving average calculation along a given width
    > Find the width at a given elevation
"""
# =============== Libraries ===============
import numpy as np

import matplotlib.pyplot as plt  # Additional plots in get_surface

# Our functions
from auto_geo.geometries import get_profiles


# =========================================

def interpolate_profile(reach, i_sect, dy):
    """
    Interpolation of the 'i_sect' + 1 profile of 'reach'

    Parameters
    ----------
    reach : Reach class
        Reach
    i_sect : int
        Index of sections. PF = 'i_sect' + 1
    dy : float
        Spacestep for interpolation

    Returns
    -------
    interpolated_profile : Numpy array
        Matrix for interpolated profile [y; z]

    """
    y_values, z_values = get_profiles(reach, i_sect)
    y_mini = int(min(y_values))  # Nice extremities for interpolation
    y_maxi = int(max(y_values)) + 1
    n_pts = int((y_maxi - y_mini) / dy + 1)  # Number of points
    # Linear interpolation for each profile
    interpolated_profile = np.zeros((n_pts, 2))
    interpolated_profile[:, 0] = np.linspace(y_mini, y_maxi, n_pts)  # new y
    interpolated_profile[:, 1] = np.interp(interpolated_profile[:, 0],
                                           y_values, z_values)
    return interpolated_profile


def moving_average(interpolated_profile, width):
    """
    Calculate the moving averages on the interpolated profile over
    width

    Parameters
    ----------
    interpolated_profile : Numpy array
        Matrix for interpolated profile [y; z]
    width : float
        Corresponding width for that profile

    Returns
    -------
    mving_avg : list of floats
        List of all possible moving average over widths'['i_sect']
        in 'interpolated_profile'

    """
    y = interpolated_profile[:, 0]  # Interpolated y
    z = interpolated_profile[:, 1]  # Interpolated z
    n_pts = len(y)
    dy = y[1] - y[0]
    # Moving average on the interpolated profile
    n_pts_width = int(width / dy)  # Number of points in that width
    mving_avg = []  # Initializing moving averages array
    if n_pts > n_pts_width + 1:  # If we have enough points to move
        for i_pt in range(n_pts - n_pts_width):
            mving_avg.append(np.average(z[i_pt: i_pt + n_pts_width]))
    else:  # Otherwise we take all we have aka n_pts
        mving_avg[0] = np.average(z)  # This is a classical mean
    return mving_avg


def find_width_at(elevation, y, z):
    """
    Get the width at a given elevation in (y, z) plane

    Parameters
    ----------
    elevation : float
        Given elevation.
    y, z : Numpy arrays
        Profile (y, z)

    Returns
    -------
    width : float
        Width of the profile at 'elevation'
    """
    ycut, zcut = cut_at(elevation, y, z)

    return max(ycut) - min(ycut)


def get_surface(y_values, z_values, elevation):
    """
    Get the wet area for a water elevation of 'elevation'

    Parameters
    ----------
    y_values, z_values : Numpy arrays
        Profile elevations (y, z)
    elevation : float
        Water elevation in meters

    Returns
    -------
    area : float
        Wet area
    """
    y_values_cut, z_values_cut = cut_at(elevation, y_values, z_values)
    width = find_width_at(elevation, y_values, z_values)

    # plt.plot(y_values, z_values)
    # plt.plot(y_values, np.zeros(len(y_values)) + elevation)
    # plt.plot(y_values_cut, z_values_cut, 'r')

    under_curve = np.trapz(z_values_cut, y_values_cut)  # Trapezoidal integral
    square_area = width * elevation
    area = square_area - under_curve
    # plt.show()
    return area


def cut_at(z_wanted, y, z):
    """
    Cut a profile (y, z) below z='z_wanted'

    Parameters
    ----------
    z_wanted: float
        Maximal elevation
    y, z: Numpy arrays
        Abscissas and elevations arrays

    Returns
    -------
    y_cut, z_cut : Numpy arrays
        Abscissas and elevations arrays cut from 'y', 'z'

    Raises
    ------
    ValueError:
        The profile is above 'z_wanted'
    """
    index_below = np.where(z <= z_wanted)
    index_below = index_below[0]  # Get rid of weird np.where format

    if index_below.size == 0:  # No index found below 'z_wanted'
        raise ValueError('All profile above elevation !')

    # Keep the values above 'z_wanted'
    z_cut = z[index_below]
    y_cut = y[index_below]

    # Look at their neighbors (which are above 'z_wanted')
    neighbors = [min(index_below) - 1, max(index_below) + 1]
    #           Just before             Just after

    if index_below[0] != 0:  # There is a point before
        # Interpolation to add the precise point where z='z_wanted' to 'y'
        y1 = np.array([y[neighbors[0]], y[index_below[0]]])
        z1 = np.array([z[neighbors[0]], z[index_below[0]]])  # Corresponding z
        p = np.polyfit(y1, z1, 1)  # z = ay +b
        a = p[0]
        b = p[1]
        sol = (z_wanted - b) / a  # y at z_wanted
        z_cut = np.concatenate(([z_wanted], z_cut))
        y_cut = np.concatenate(([sol], y_cut))

    if index_below[-1] != len(y) - 1:  # There is a point after
        # Idem after
        y2 = np.array([y[neighbors[1]], y[index_below[-1]]])
        z2 = np.array([z[neighbors[1]], z[index_below[-1]]])  # Corresponding z
        p = np.polyfit(y2, z2, 1)  # z = ay +b
        a = p[0]
        b = p[1]
        sol = (z_wanted - b) / a  # y at z_wanted

        z_cut = np.concatenate((z_cut, [z_wanted]))
        y_cut = np.concatenate((y_cut, [sol]))

    return y_cut, z_cut


def get_perimeter(y_values, z_values, elevation):
    """
    Get the wet perimeter for a water elevation of 'elevation'

    Parameters
    ----------
    y_values, z_values : Numpy arrays
        Profile elevations (y, z)
    elevation : float
        Water elevation in meters

    Returns
    -------
    perimeter : float
        Wet perimeter
    """
    y_values_cut, z_values_cut = cut_at(elevation, y_values, z_values)
    perimeter = 0
    n = len(y_values_cut)
    a = np.array([y_values_cut[0], z_values_cut[0]])
    for i in range(1, n):
        b = np.array([y_values_cut[i], z_values_cut[i]])
        ab = b - a  # Vector AB coordinates
        norm_ab = np.sqrt(ab[0] ** 2 + ab[1] ** 2)
        perimeter += norm_ab
        a = b
    return perimeter

# === Test part ===
if __name__ == '__main__':
    print('Test of : get_surface')
    # Random trapeze
    y_values = np.random.rand(4)
    y_values = 1000 * np.sort(y_values)
    z_values = np.random.rand(2)
    z_values = 1000 * np.sort(z_values)
    z_values = np.concatenate((np.flip(z_values), z_values), axis=None)

    plt.figure()
    plt.plot(y_values, z_values, '-')
    plt.grid(b=True, which='major', color='#666666', linestyle='-',
             alpha=0.4)
    plt.minorticks_on()
    plt.grid(b=True, which='minor', color='#999999', linestyle='-',
             alpha=0.2)

    b1 = y_values[2] - y_values[1]  # Small base
    b2 = y_values[-1] - y_values[0]  # Big base
    h = max(z_values) - min(z_values)  # Height
    elevation = max(z_values)  # Upper elevation
    S = (b1 + b2) * h / 2  # Trapeze area

    S_eval = get_surface(y_values, z_values, elevation)
    print(f"Trapeze area = {S}")
    print(f'Evaluated : {S_eval}')
    print(f'Error is {S_eval - S}\n')

    print('Test of : find_width_at')
    b = find_width_at(elevation, y_values, z_values)
    print(f'Trapeze width = {b2}')
    print(f'Evaluated : {b}')
    print(f'Error is {b - b2}')
    elevation = np.average(z_values)  # Mean elevation
    y1 = y_values[0] + (y_values[1] - y_values[0]) / 2
    y2 = y_values[2] + (y_values[3] - y_values[2]) / 2
    L = y2 - y1  # Width of the half-trapeze

    b = find_width_at(elevation, y_values, z_values)
    print(f'Trapeze mean width = {L}')
    print(f'Evaluated : {b}')
    print(f'Error is {b - L}\n')
    plt.plot(y_values, 4 * [elevation])
    # plt.show()

    print('Test of : get_perimeter')

    height = elevation - min(z_values)
    base_left = y_values[1] - y1
    pythagore_left = np.sqrt(height**2 + base_left**2)
    base_right = y2 - y_values[2]
    pythagore_right = np.sqrt(height ** 2 + base_right ** 2)
    perimeter = b1 + pythagore_left + pythagore_right
    perimeter_eval = get_perimeter(y_values, z_values, elevation)
    print(f'Half-trapeze perimeter = {perimeter}')
    print(f'Evaluated : {perimeter_eval}')
    print(f'Error is {perimeter - perimeter_eval}\n')
