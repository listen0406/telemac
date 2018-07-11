#!/usr/bin/env python
# _____                                         ______________________________
# ____/ Test case validation Toolkit /_____________________________/
#
#
from __future__ import print_function
from numpy import sqrt, zeros
###############################################################################
def mapdiff(a1, a2, notime=False):
    """
    Function used in the xml files to do the comparaison between two files.
    @brief Create a new values containing the diff of the values
    of the two arguments

    @param a1 A Values object containing the keys {support,names,values,time}
    @param a2 A Values object containing the keys {support,names,values,time}
    @notime (optional) allow comparison of result with different time
    @return A 4-uple (time,nameOfTheVariables,support,values)
    """
    # Cheking they have the same shape should be (ntime,nvar,npoin)
    diff = zeros(a2.values.shape, dtype=a2.values.dtype)
    # With ntime = 1
    if a1.values.shape != a2.values.shape:
        print("Error in files the two array do not have the same shape")
        print("a1 shape: " + repr(a1.values.shape))
        print("a2 shape: " + repr(a2.values.shape))
        return None
    # Shape of the values should be (ntime,nvar,npoin)
    _, nvar, npoin = a2.values.shape
    # Checking that it is the same variables in each files
    for ivar in range(nvar):
        if a1.names[ivar][0:15] != a2.names[ivar][0:15]:
            raise Exception([{\
                'name': 'mapdiff',
                'msg': 'The name of the two variable are different \n' + \
                        a1.names[ivar][0:15] + ' for a1\n' + \
                        a2.names[ivar][0:15] + ' for a2'}])
    # Checking if we have the same time step
#    if notime == False:
    if not notime:
        if abs(a1.time[0] - a2.time[0]) > 1e-6:
            raise Exception([{\
                'name': 'mapdiff',
                'msg': 'The time of the two times are different \n' + \
                        str(a1.time[0]) + ' for a1\n' + \
                        str(a2.time[0]) + ' for a2'}])
    # Making a1-a2 for each variable and each point
    for ivar in range(nvar):
        for i in range(npoin):
            diff[0][ivar][i] = abs(a2.values[0][ivar][i] \
                                    - a1.values[0][ivar][i])
    return a2.time, a2.names, a2.support, diff
###############################################################################
def norm_l1(diff):
    """
    Compute the l1 norm for the difference between v1 and v2

    @param diff Vector containing |x1 - x2|
    """
    err = sum(diff)
    return err
###############################################################################
def norm_l2(diff):
    """
    Compute the l2 norm for the difference between v1 and v2

    @param diff Vector containing |x1 - x2|
    """
    err = sqrt(sum(diff*diff))
    return err
###############################################################################
def norm_linf(diff):
    """
    Compute the linf norm for the difference between v1 and v2

    @param diff Vector containing |x1 - x2|
    """
    err = max(diff)
    return err
###############################################################################
def checkval(a0, eps, norm='linf'):
    """
    @brief Will loop on all variable and display the max error

    @param a0 A Values object containg the difference between two results
    @param eps The epsilon for each variable or a global one
    @return True if all the variable max are below EPS; False otherwise
    """
    _, nvar, _ = a0.values.shape
    # Getting eps for each variable
    force_success = False
    if not eps:
        force_success = True
        # if eps is empty setting default value i.e. 1.e-4
        print(" "*8+"~> TODO: Set Epsilon value")
        final_eps = [1.e-4]*nvar
    elif len(eps) == 1:
        # If only one was given using it for all the variables
        final_eps = [eps[0]] * nvar
    elif len(eps) != nvar:
        # Otherwise one mus be given for each variable
        print("Error in length of espilon")
        return False
    else:
        final_eps = eps
    print(" " * 8 + "~> Validation for time (in reference file):" + \
            str(a0.time[0]))
    # Loop on variables
    value = False
    for ivar in range(nvar):
        if norm == 'l1':
            err = norm_l1(a0.values[0][ivar])
        elif norm == 'l2':
            err = norm_l2(a0.values[0][ivar])
        elif norm == 'linf':
            err = norm_linf(a0.values[0][ivar])
        else:
            err = norm_linf(a0.values[0][ivar])
        print(" " * 10 + "- Difference for variable " + a0.names[ivar] + \
                ": " + str(err))
        if err >= final_eps[ivar]:
            print(" " * 12 + "Epsilon reached" + str(final_eps[ivar]))
            value = True
    return value and (not force_success)
