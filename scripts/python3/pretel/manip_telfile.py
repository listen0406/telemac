"""@author TELEMAC-MASCARET Consortium

   Manipulation of Telemac files (mesh, results files)
"""
from os import path, remove

import numpy as np

from data_manip.extraction.telemac_file import TelemacFile
from utils.exceptions import TelemacException


def scan(tel_file, bnd_file, data):
    """
    Ascii dump of content of TelemacFile

    @param tel_file (str) Name of the telemac file
    @param bnd_file (str) Name of the boundary file
    @param data (boolean) If True display data information as well
    """

    res = TelemacFile(tel_file, bnd_file=bnd_file)

    res.print_info(full=data)

def diff(tel_file1, tel_file2, diff_file):
    """
    Creates a file that is the difference between two files (file1 - file2) of
    the same shape (same mesh same number of variable and same number of
    records)

    @param tel_file1 (str) Name of the first file
    @param tel_file1 (str) Name of the second file
    @param diff_file (str) Name of the file containing the difference
    """
    res1 = TelemacFile(tel_file1)
    res2 = TelemacFile(tel_file2)
    if path.exists(diff_file):
        print(" ~> Deleting eixisting diff_file: {}".format(diff_file))
        remove(diff_file)
    dif = TelemacFile(diff_file, access='w')

    res1.read()
    res2.read()

    if res1._values.shape != res2._values.shape:
        raise TelemacException(
            "Different shape between files (ntimestep, nvar, npoin):\n"
            "{}: {}\n{}: {}"
            .format(tel_file1, res1._values.shape,
                    tel_file2, res2._values.shape))

    dif.read(res1)

    for time in range(res1.ntimestep):
        for var in range(res1.nvar):
            dif._values[time, var, :] -= res2._values[time, var, :]

    dif.write()

def diff_ascii(tel_file1, tel_file2, epsilon):
    """
    print a summary of the diff between two files

    @param tel_file1 (str) Path of file1
    @param tel_file2 (str) Path of file2
    @param epsilon (float) Threshold below which two values are consireded equals
    """

    res1 = TelemacFile(tel_file1)
    fname1 = path.basename(res1.file_name)
    res2 = TelemacFile(tel_file2)
    fname2 = path.basename(res2.file_name)

    failed = False

    print('\n\nHeader differences: \n'+72*'~'+'\n')

    # ~~> File formats
    # TODO: Compare endianess
    if res1.fformat != res2.fformat:
        print('\n  <> File formats:\n')
        precision = "SINGLE" if res1 in ['SERAFIN'] else "DOUBLE"
        print('     + {} is {} PRECISION'\
              .format(fname1, precision))
        precision = "SINGLE" if res1 in ['SERAFIN'] else "DOUBLE"
        print('     + {} is {} PRECISION'\
              .format(fname2, precision))

    # ~~> File geometries
    mes = ''
    if res1.nelem2 != res2.nelem2:
        mes = mes + '     + nelem2 = {} in {}\n'.format(res1.nelem2, fname1)
        mes = mes + '     * nelem2 = {} in {}\n'.format(res2.nelem2, fname2)
        mes = mes + '\n'
    if res1.npoin2 != res2.npoin2:
        mes = mes + '     + npoin2 = {} in {}\n'.format(res1.npoin2, fname1)
        mes = mes + '     * npoin2 = {} in {}\n'.format(res2.npoin2, fname2)
        mes = mes + '\n'
    if res1.nplan != res2.nplan:
        mes = mes + '     + nplan = {} in {}\n'.format(res1.nplan, fname1)
        mes = mes + '     * nplan = {} in {}\n'.format(res2.nplan, fname2)
        mes = mes + '\n'
    if mes != '':
        print('\n  <> Geometry:\n'+mes)
        failed = True
        print('\n  /!\\different geometries. The files are not comparables.\n')
        return failed

    # ~~> File trangulations
    diff1 = res1.ikle2 - res2.ikle2
    if np.argwhere(diff1 > [0, 0, 0]):
        print('\n  <> 2D Triangulation:\n')
        print('     + number of mismatches: '+\
                repr(len(np.argwhere(diff1 == [0, 0, 0]).T[0])))
        print('     + mismatched elements: '+\
                repr(np.argwhere(diff1 == [0, 0, 0]).T[0][::3]))

    # ~~> File geo-localisation
    diff1 = np.sqrt(np.power((res1.meshx-res2.meshx), 2) + \
                    np.power((res1.meshy-res2.meshy), 2))
    points = np.argwhere(diff1 > epsilon).ravel()
    if points:
        print('\n  <> Geo-Localisation:\n')
        print('     + maximum distance between points : '+\
              str(max(diff1[points])))
        pt_th = 100*len(points)/len(diff1)
        print('     + number of points above clocelyness threshold : '+\
              str(len(points))+' (i.points. '+str(pt_th)+'% of points)')
        print('     + node numbers : '+
              repr(np.arange(res1.npoin3)[points]))

    # ~~> File contents

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Data differences ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    var_failed = True
    mes = '\n  <> List of variable names:\n'
    cmn_vars = []
    mes = mes + '\n     + '+fname1
    for var in res1.varnames:
        if var in res2.varnames:
            mes = mes + '\n        = '+var
            cmn_vars.append(var)
        else:
            mes = mes + '\n        * '+var
            var_failed = True
    mes = mes + '\n     + '+fname2
    for var in res2.varnames:
        if var in res1.varnames:
            mes = mes + '\n        = '+var
        else:
            mes = mes + '\n        * '+var
            var_failed = True
    print(mes)

    if not cmn_vars:
        failed = True
        print('\n  /!\\ no common variables. The files are not comparables.\n')

    # ~~> File reference dates and times
    if max(np.array(res1.datetime) - np.array(res2.datetime)) > 0:
        print('\n  <> Different reference dates:')
        print('     + {}: {}'.format(fname1, res1.datetime))
        print('     + {}: {}'.format(fname2, res2.datetime))

    # ~~> File time frames
    time_failed = False
    mes = '\n  <> List of time frames:\n'
    if res1.ntimestep != res2.ntimestep:
        print('\n  <> Different Number of time steps:')
        print('     + {}: {}'.format(fname1, res1.ntimestep))
        print('     + {}: {}'.format(fname2, res2.ntimestep))
        time_failed = True
    # ~~> correct if not bypassed
    diff1 = np.setdiff1d(res1.times, res2.times)
    if diff1.size != 0:
        time_failed = True
        mes = mes + '\n     + frames only in '+fname1+' : '+\
                ', '.join(['{0:.2f}'.format(i) for i in diff1])
    diff1 = np.setdiff1d(res2.times, res1.times)
    if diff1.size != 0:
        time_failed = True
        mes = mes + '\n     + frames only in '+fname2+' : '+\
                ', '.join(['{0:.2f}'.format(i) for i in diff1])
    times = np.intersect1d(res1.times, res2.times)
    if times.size != 0:
        mes = mes + '\n     + frames in both files: '+\
              ', '.join([str(i) for i in times])
        print(mes)
    else:
        failed = True
        print('\n  /!\\ no common time frames. '\
                'The files are not comparables.\n')
        return failed

    if failed:
        return failed

    print('\n\nCore differences: \n'+72*'~'+'\n')

    # Do compraison for common times and variables
    data_failed = False
    for time in times:
        itime1 = np.where(res1.times == time)[0][0]
        itime2 = np.where(res2.times == time)[0][0]
        for var in cmn_vars:
            var1 = res1.get_data_value(var, itime1)
            var2 = res2.get_data_value(var, itime2)
            time1 = res1.times[itime1]
            time2 = res2.times[itime2]
            diff1 = np.absolute(var1 - var2).ravel()
            points = np.argwhere(diff1 > epsilon).ravel()
            if points.size != 0:
                data_failed = True
                print("\n  <> Frame: {itime1} / {itime2} (times: {time1} "
                      "/ {time2}), Variable: {var}\n"\
                      .format(itime1=itime1,
                              itime2=itime2,
                              time1=time1,
                              time2=time2,
                              var=var))
                print('     + max difference: ', max(diff1[points]))
                print('     + number of values above threshold : '+
                      str(len(points))+' (i.points. '+
                      str(100*len(points)/len(diff1))+
                      '% of points)')
                print('     + node numbers :          '+
                      repr(np.arange(res1.npoin3)[points]))
                print('     + values at those nodes : '+
                      repr(diff1[np.arange(res1.npoin3)[points]]))
    if not data_failed:
        print('  <> No differences in data to the epsilon: {}'.format(epsilon))

    return data_failed or var_failed or time_failed or failed
