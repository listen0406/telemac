"""
Verifications on steering file content
"""
from datetime import datetime, timedelta
import re
import numpy as np
from data_manip.extraction.telemac_file import TelemacFile

def check_cas(module, cas):
    """
    Does some check on the steering file

    @param cas (TelemacCas) steering file
    """
    if cas.lang == 'fr':
        default = 'DEFAUT'
    else:
        default = 'DEFAUT1'

    print("\n  ~>  Checking default values:\n")
    for key in cas.values:
        data = cas.dico.data[key]
        if default in data:
            if cas.values[key] == data[default]:
                print('{} set to default value {}'.format(key, data[default]))

    check_time(module, cas)

def get_simulation_date(module, cas):
    """
    Get the beginning and ending time of the simulation

    @param cas (TelemacCas) Steerinf file
    """

    start_date = datetime(1900, 1, 1)
    end_date = datetime(1900, 1, 1)

    if module in ['telemac2d', 'telemac3d']:

        ntimestep = cas.get("NUMBER OF TIME STEPS")
        time_step = cas.get("TIME STEP")
        duration = cas.get("DURATION", 0.0)

        ntimestep = max(ntimestep, int(duration/time_step + 0.5))

        previous_file = cas.get("PREVIOUS COMPUTATION FILE")
        tel_date = get_cas_date(module, cas)

        if previous_file != '':
            # Get time from previous computation file
            record_prev = cas.get('RECORD NUMBER FOR RESTART')
            # Record are starting from 0 in python 1 n the steering file
            # -1 in steering file means last time step
            if record_prev != -1:
                record_prev -= 1
            date, _, time = get_file_date(previous_file, last=record_prev)
            start_date = date + timedelta(seconds=time)
        else:
            start_date = tel_date

        end_date = start_date + timedelta(seconds=ntimestep*time_step)

    return start_date, end_date


def get_file_date(file_name, last=-1):
    """
    Get date, first time last time from file

    @param file_name (str) Name of the file

    @returns (datetime, float, float)
    """
    res = TelemacFile(file_name)
    date = res.datetime
    # Default date
    if all(date[0:3] == 0):
        date[0:3] = [1900, 1, 1]
    date = datetime(date[0], date[1], date[2],
                    date[3], date[4], date[5])
    begin = res.times[0]
    end = res.times[last]
    res.close()

    return date, begin, end

def get_cas_date(module, cas):
    """
    Get date from steering file

    @param module (str) Name of the telemac module
    @param cas (TelemacCas) Steerfin file

    @returns (datetime)
    """
    tel_date = None
    if module in ['telemac2d', 'telemac3d']:
        # If no date using 1900-01-01
        tel_date = cas.get('ORIGINAL DATE OF TIME')
        if tel_date == [0, 0, 0]:
            tel_date = [1900, 1, 1]
        tel_time = cas.get('ORIGINAL HOUR OF TIME')
        tel_date = datetime(tel_date[0], tel_date[1], tel_date[2],
                            tel_time[0], tel_time[1], tel_time[2])

    return tel_date

def get_lid_date(file_name):
    """
    Get start time, end time and date from a liq boundary file like file

    @param file_name (str) name of the file

    @returns
    """
    data = np.loadtxt(file_name, dtype=str)

    # Identify column containing the time (not always the first one)
    data_col = -1
    for row in data:
        for i, val in enumerate(row):
            if val.upper() == 'T':
                data_col = i
                break
        if data_col != -1:
            break

    if data_col == -1:
        data_col = 0

    is_number = re.compile(r"-?\d+(.\d+)?")
    data_row = 0
    for i, val in enumerate(data[:, data_col]):
        if is_number.match(val):
            data_row = i
            break

    time_start = float(data[data_row, data_col])
    time_end = float(data[-1, data_col])

    # check in the head if there is a reference date
    date = datetime(1900, 1, 1)
    with open(file_name, 'r') as f:
        for line in f.readlines():
            if line[0] != '#':
                break
            if line.startswith('#REFDATE'):
                date = datetime.strptime(line[9:].strip(),
                                         "%Y-%m-%d %H:%M:%S")

    return time_start, time_end, date

def check_time(module, cas):
    """
    Checking time coherence between input files and steering file info

    @param cas (TelemacCas) Steering file
    """

    passed = True

    print("  ~> Displaying simulation date")
    start_date, end_date = get_simulation_date(module, cas)
    print("Starting date: {}".format(start_date))
    print("Ending date:   {}".format(end_date))

    if module not in ['telemac2d', 'telemac3d']:
        return

    atmospheric_file = cas.get('BINARY ATMOSPHERIC DATA FILE')
    if atmospheric_file != '':
        print('  ~> Checking atmo binary file time coherence')
        meteo_date, time_start, time_end = get_file_date(atmospheric_file)
        meteo_start = meteo_date + timedelta(seconds=time_start)
        meteo_end = meteo_date + timedelta(seconds=time_end)
        print("Time range of the atmospheric data  {} to {}"
              .format(meteo_start, meteo_end))

        if start_date < meteo_start:
            print("The simulation starts at {} whereas the atmo binary "
                  "file starts at {}"
                  .format(start_date, meteo_start))
            passed = False
        if end_date > meteo_end:
            print("The simulation ends at {} whereas the atmo binary "
                  "file ends at {}"
                  .format(end_date, meteo_end))
            passed = False

        if passed:
            print("  ~> OK")
        else:
            print("  ~> Failed")

    ascii_meteo_file = cas.get('ASCII ATMOSPHERIC DATA FILE')
    if ascii_meteo_file != '':
        free_atmo = cas.get('FREE FORMAT FOR ATMOSPHERIC DATA FILE')
        if free_atmo is False:
            print('  ~> Checking atmo ascii file time coherence')
            time_start, time_end, date = get_lid_date(ascii_meteo_file)

            meteo_start = date + timedelta(seconds=time_start)
            meteo_end = date + timedelta(seconds=time_end)
            print("Time range of the atmospheric data  {} to {}"
                  .format(meteo_start, meteo_end))

            if start_date < meteo_start:
                print("The simulation starts at {} whereas the atmo ascii "
                      "file starts at {}"
                      .format(start_date, meteo_start))
                passed = False
            if end_date > meteo_end:
                print("The simulation ends at {} whereas the atmo ascii "
                      "file ends at {}"
                      .format(end_date, meteo_end))
                passed = False

            if passed:
                print("  ~> OK")
            else:
                print("  ~> Failed")
        else:
            print('  ~> No checking atmo ascii file time coherence as free format')

    liq_bnd_file = cas.get('LIQUID BOUNDARIES FILE')
    if liq_bnd_file != '':
        print('  ~> Checking liquid boundaries file time coherence')
        time_start, time_end, date = get_lid_date(liq_bnd_file)

        liq_start = date + timedelta(seconds=time_start)
        liq_end = date + timedelta(seconds=time_end)
        print("Time range of the liquid boundary data  {} to {}"
              .format(liq_start, liq_end))

        if start_date < liq_start:
            print("The simulation starts at {} whereas the liquid boundaries "
                  "file starts at {}"
                  .format(start_date, liq_start))
            passed = False
        if end_date > liq_end:
            print("The simulation ends at {} whereas the liquid boundaries "
                "file ends at {}"
                  .format(end_date, liq_end))
            passed = False

        if passed:
            print("  ~> OK")
        else:
            print("  ~> Failed")

    src_file = cas.get('SOURCES FILE')
    if src_file != '':
        print('  ~> Checking sources file time coherence')
        time_start, time_end, date = get_lid_date(src_file)

        src_start = date + timedelta(seconds=time_start)
        src_end = date + timedelta(seconds=time_end)
        print("Time range of the source data  {} to {}"
              .format(src_start, src_end))

        if start_date < src_start:
            print("The simulation starts at {} whereas the sources "
                  "file starts at {}"
                  .format(start_date, src_start))
            passed = False
        if end_date > src_end:
            print("The simulation ends at {} whereas the sources "
                  "file ends at {}"
                  .format(end_date, src_end))
            passed = False

        if passed:
            print("  ~> OK")
        else:
            print("  ~> Failed")

    if module != 'telemac3d':
        return

    bnd_bin_file = cas.get('BINARY BOUNDARY DATA FILE', '')
    if bnd_bin_file != '':
        print('  ~> Checking binary boundary file time coherence')
        bnd_bin_date, time_start, time_end = get_file_date(bnd_bin_file)
        bnd_bin_start = bnd_bin_date + timedelta(seconds=time_start)
        bnd_bin_end = bnd_bin_date + timedelta(seconds=time_end)
        print("Time range of the atmospheric data  {} to {}"
              .format(bnd_bin_start, bnd_bin_end))

        if start_date < bnd_bin_start:
            print("The simulation starts at {} whereas the binary boundary"
                  "file starts at {}"
                  .format(start_date, bnd_bin_start))
            passed = False
        if end_date > bnd_bin_end:
            print("The simulation ends at {} whereas the binary boundary "
                  "file ends at {}"
                  .format(end_date, bnd_bin_end))
            passed = False

        if passed:
            print("  ~> OK")
        else:
            print("  ~> Failed")
