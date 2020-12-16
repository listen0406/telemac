"""@author TELEMAC-MASCARET Consortium

   Manipulation of Telemac files (mesh, results files)
"""
from os import path, remove
from datetime import datetime

import numpy as np

from data_manip.extraction.telemac_file import TelemacFile
from data_manip.conversion import convert_utm as utm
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
    @param epsilon (float) Threshold below which two values are consireded
    equals
    """

    res1 = TelemacFile(tel_file1)
    fname1 = path.basename(res1.file_name)
    res2 = TelemacFile(tel_file2)
    fname2 = path.basename(res2.file_name)

    failed = False

    print('\n\nHeader differences: \n'+72*'~'+'\n')

    # ~~> File formats
    if res1.endian != res2.endian:
        print('\n  <> File endianess:\n')
        print('     + {} is in {}'.format(fname1, res1.endian))
        print('     + {} is in {}'.format(fname2, res2.endian))
    if res1.fformat != res2.fformat:
        print('\n  <> File formats:\n')
        precision = "SINGLE" if res1 in ['SERAFIN'] else "DOUBLE"
        print('     + {} is {} PRECISION'\
              .format(fname1, precision))
        precision = "SINGLE" if res2 in ['SERAFIN'] else "DOUBLE"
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

def alter(input_file, output_file,
          bnd_file=None,
          title=None, in_datetime=None,
          toogle_precision=False,
          toogle_endian=False,
          add_x=0., mul_x=1., add_y=0., mul_y=1.,
          sph2ll=False, ll2sph=False,
          longitude=None, latitude=None,
          utm2ll=False, ll2utm=False,
          zone=None, zone_letter=None,
          in_vars=None, rename_var=None,
          modif_var=None, add_var=0., mul_var=1.,
          tfrom=0, tstep=1, tend=-1,
          reset_time=False, add_time=0., mul_time=1.,
          force=False):
    """
    Apply modifications to a TelemacFile to create a new one

    @param input_file (str) Input file
    @param output_file (str) Output file
    @param bnd_file (str) Boundary file
    @param title (str) Title to set
    @param in_datetime (str) Date and time to set (format: YYYY-MM-DD HH:MM:SS)
    @param input_file (str) Input file
    @param toogle_precision (bool) If True will invert precision
    @param toogle_endian (bool) If True will invert endianess
    @param add_x (float) Value added to X coordiantes (X=mul_x*X+add_x)
    @param mul_x (float) Value multiplicated to X coordiantes (X=mul_x*X+add_x)
    @param add_y (float) Value added to Y coordiantes (Y=mul_y*Y+add_y)
    @param mul_y (float) Value multiplicated to Y coordiantes (Y=mul_y*Y+add_y)
    @param sph2ll (bool) Converter coordiantes from spherical to long/lat
    @param ll2sph (bool) Converter coordiantes from long/lat to spherical
    @param longitude (int) longitude for conversion
    @param latitude (int) atitude for conversion
    @param utm2ll (bool) Converter coordiantes from UTM to long/lat
    @param ll2utm (bool) Converter coordiantes from long/lat to UTM
    @param zone (int) zone for UTM conversion
    @param zone_letter (int) zone letter for UTM conversion
    @param in_vars (str) List of variables to keep in file ("," separated)
    @param rename_var (str) Command to rename a variable
                            (format: old_name=new_name)
    @param modif_var (str) Name of the variable to modify
                           (VAR=mul_var*VAR+add_var)
    @param add_var (float) Value added to variable
    @param mul_var (float) Value multiplicated to variable
    @param tfrom (int) First record to add in output file
    @param tstep (int) Step between each record to add in output file
    @param tend (int) Last Record to add in output file
    @param reset_time (bool) If True reset first record time to zero and
                             substract its value to all the other times
    @param add_time (float) Value added to times (T=mul_time*T+add_time)
    @param mul_time (float) Value multiplicated to times (T=mul_time*T+add_time)
    @param force (bool) Will remove output file if it already exist
    """
    inres = TelemacFile(input_file, bnd_file=bnd_file)

    fformat = inres.fformat
    if toogle_precision:
        if inres.fformat == 'SERAFIN':
            print(" ~> Switching to double precision")
            fformat = 'SERAFIND'
        elif inres.fformat == 'SERAFIND':
            print(" ~> Switching to single precision")
            fformat = 'SERAFIN'
        else:
            print("Precision can only be switched if the file is in SERAFIN or SERAFIND")

    if toogle_endian:
        if inres.fformat not in ['SERAFIN', 'SERAFIND']:
            print("Endianess can only be switched if the file is in SERAFIN or SERAFIND")
        else:
            endian = inres.get_endianess()
            if endian == 'LITTLE_ENDIAN':
                print(" ~> Switching to BIG_ENDIAN")
                inres.set_endianess('BIG_ENDIAN')
            else:
                print(" ~> Switching to LITTLE_ENDIAN")
                inres.set_endianess('LITTLE_ENDIAN')

    # Changing title
    if title is None:
        title = inres.title
    else:
        print(" ~> New title: "+title)

    # Changin date
    if in_datetime is not None:
        my_datetime = datetime.strptime(in_datetime, '%Y-%m-%d %H:%M:%S')
        date = [my_datetime.year, my_datetime.month, my_datetime.day,
                my_datetime.hour, my_datetime.minute, my_datetime.second]
        print(" ~> New date: {}".format(my_datetime))
    else:
        date = inres.datetime

    if mul_x != 1. or add_x != 0.:
        print(" ~> modification of coord x: {}*x+{}".format(mul_x, add_x))
    meshx = inres.meshx*mul_x + add_x
    if mul_y != 1. or add_y != 0.:
        print(" ~> modification of coord y: {}*y+{}".format(mul_y, add_y))
    meshy = inres.meshy*mul_y + add_y

    # converter mesh coordinates
    if sph2ll:
        print(" ~> Converting from spherical to Longitude/Latitude")
        meshx, meshy = spherical2longlat(meshx, meshy, longitude, latitude)
    if ll2sph:
        print(" ~> Converting from Longitude/Latitude to spherical")
        meshx, meshy = longlat2spherical(meshx, meshy, longitude, latitude)
    if ll2utm:
        print(" ~> Converting from Longitude/Latitude to UTM")
        meshx, meshy = longlat2utm(meshx, meshy, zone, zone_letter)
    if utm2ll:
        print(" ~> Converting from UTM to Longitude/Latitude")
        meshx, meshy = utm2longlat(meshx, meshy, zone, zone_letter)

    # List of variable to keep vars (, separated)
    if in_vars is not None:
        out_vars = []
        in_varnames = in_vars.split(",")
        print(" ~> Modif in variables:")
        for name, unit in zip(inres.varnames, inres.varunits):
            if name in in_varnames:
                print(" "*4+"Using {} {}".format(name, unit))
                out_vars.append((name, unit))
            else:
                print(" "*4+"Removing {} {}".format(name, unit))
        in_vars = out_vars
    else:
        in_vars = list(zip(inres.varnames, inres.varunits))
        out_vars = list(zip(inres.varnames, inres.varunits))

    # Renaming variable
    if rename_var is not None:
        old_name, new_name = rename_var.split("=")
        print("{} -> {}".format(old_name, new_name))

        tmp_vars = out_vars
        out_vars = []
        renamed = False
        for name, unit in tmp_vars:
            name2 = name.replace(old_name, new_name)
            if name2 != name:
                renamed = True
                print(" ~> Renaming {} -> {}".format(name, name2))
            out_vars.append((name2, unit))
        if not renamed:
            raise TelemacException(
                "Issue with you renaming no variable matched "
                "the conversion:\n{}".format(rename_var))


    # Records to keep (from, stop, step)
    if tend < 0:
        tend = inres.ntimestep + tend
    if tfrom < 0:
        tfrom = inres.ntimestep + tfrom
    out_records = range(tfrom, tend+1, tstep)

    # Build times array
    out_times = inres.times[out_records]

    if len(out_times) != inres.ntimestep:
        records = ["{}".format(i) for i in out_records]
        print(" ~> New range of records: [{}]".format(", ".join(records)))
        print(" ~> New range of times: {}".format(out_times))

    if reset_time:
        out_times -= out_times[0]
        print(" ~> reseting time from 0: {}".format(out_times))

    out_times = out_times*mul_time + add_time

    if mul_time != 1. or add_time != 0.:
        print(" ~> modification of times: {}*time+{}".format(mul_time, add_time))

    # Compute out_bnd_file name
    if bnd_file is not None:
        root, ext = path.splitext(output_file)
        out_ext = '.bnd' if fformat == 'MED' else '.cli'
        out_bnd_file = root + out_ext
    else:
        out_bnd_file = None

    if force:
        if path.exists(output_file):
            print(" ~> Removing: "+output_file)
            remove(output_file)
        if bnd_file is not None:
            if path.exists(out_bnd_file):
                print(" ~> Removing: "+out_bnd_file)
                remove(out_bnd_file)

    outres = TelemacFile(output_file, fformat=fformat,
                         bnd_file=out_bnd_file,
                         access='w')

    outres.add_header(title, date)

    outres.add_mesh(meshx, meshy, inres.ikle3,
                    z=None, nplan=inres.nplan,
                    orig=(inres.x_orig, inres.y_orig))

    # Adding boundary information
    outres._nptfr = inres.nptfr
    outres._ipob3 = inres.ipob3
    if bnd_file is not None:
        outres.typ_bnd_elem = inres.typ_bnd_elem
        outres._nelebd = inres.nelebd
        outres._bnd_info = inres.bnd_info
        outres._ikle_bnd = inres.ikle_bnd
        outres._nbor = inres.nbor

    # Time steps must be added first otherwise an aditional record will be
    # added when we add a variable and there a re no time step
    for time in out_times:
        outres.add_time_step(time)
    for name, unit in out_vars:
        outres.add_variable(name, unit)

    for i, (out_name, _) in enumerate(out_vars):
        out_itime = 0
        in_name, _ = in_vars[i]
        for itime in out_records:
            value = inres.get_data_value(in_name, itime)
            if out_name == modif_var:
                print(" ~> Modifying {} at {:.2f}s: {}*val+{}"\
                      .format(out_name, out_times[out_itime], mul_var, add_var))
                value = value*mul_var + add_var
            outres.add_data_value(out_name, out_itime, value)
            out_itime += 1

    outres.write()

    inres.close()
    outres.close()

    outres = TelemacFile(output_file)


def spherical2longlat(x, y, longitude, latitude):
    """
    convert coordinates from spherical to longitude and latitude

    @param x (np.array) X coordinates
    @param y (np.array) Y coordinates
    @param longitude (float) Longitude
    @param latitude (float) Latitude

    """
    radius = 6371000.
    long0 = np.deg2rad(longitude)
    lat0 = np.deg2rad(latitude)
    const = np.tan(lat0/2. + np.pi/4.)
    meshx = np.rad2deg(x/radius + long0)
    expo = np.exp(y/radius)
    meshy = np.rad2deg(2.*np.arctan(const*expo) - np.pi/2.)

    return meshx, meshy

def longlat2spherical(x, y, longitude, latitude):
    """
    convert coordinates from Longitude and latitude to Spherical

    @param x (np.array) X coordinates
    @param y (np.array) Y coordinates
    @param longitude (float) Longitude
    @param latitude (float) Latitude

    """
    radius = 6371000.
    long0 = np.deg2rad(longitude)
    lat0 = np.deg2rad(latitude)
    meshx = radius * (np.deg2rad(x) - long0)
    meshy = radius * \
              (np.log(np.tan(np.deg2rad(y)/2. + np.pi/4.)) \
                      - np.log(np.tan(lat0/2. + np.pi/4.)))

    return meshx, meshy

def longlat2utm(x, y, zone=None, zone_letter=None):
    """
    convert coordinates from Longitude and latitude to UTM

    @param x (np.array) X coordinates
    @param y (np.array) Y coordinates
    @param zone (float) Zone
    @param zone_letter (float) Zone letter

    @returns (x, y) converted coordinates
    """

    meshx, meshy, zone, zone_letter = \
              utm.from_latlon(x, y,
                              force_zone_number=zone,
                              force_zone_letter=zone_letter)
    return meshx, meshy

def utm2longlat(x, y, zone, zone_letter):
    """
    convert coordinates from UTM to Longitude and latitude

    @param x (np.array) X coordinates
    @param y (np.array) Y coordinates
    @param zone (float) Zone
    @param zone_letter (float) Zone letter

    @returns (x, y) converted coordinates
    """
    meshx, meshy = \
              utm.to_latlon(x, y,
                            zone, zone_letter)

    return meshx, meshy
