r""" @brief collection of processing methods for runcode.py
"""

from __future__ import print_function
import shutil
from time import localtime, strftime
from os import path, chdir, remove, listdir, getcwd
from execution.parser_keywords import scan_cas, read_cas, get_cas_lang,\
                                     get_key_word, set_key_value
from utils.files import symlink_file, get_file_content,\
                        put_file_content, remove_directories,\
                        create_directories, is_newer,\
                        copy_files, copy_file
from utils.messages import Messages, filter_message
from execution.get import get_ncsize

def check_para_tilling(onctile, oncnode, oncsize, ncruns, ncsize):
    """
    @brief Check the consistency between number of core
           / processors and domains.

    The logic is as follows:
    > First, nctile is the one parameter we cannot modify, unless
         ncnode and ncsize are provided.
    > If ncruns > 1, then ncsize and nctile will not be adjusted,
         but:
         - if ncnode is given by the user, there will be no
              adjustment, even if the resource allocated ncnode * nctile
              might be too much or too few.
         - if ncnode is not provided, the ncnode will be adjusted to
              best fit ncsize * ncruns with a constant nctile.
    > If ncruns = 1, then normal adjustment will be done, with:
         - if ncnode is given by the user then ...
              + if ncsize is given by the user, there will be a
                    re-adjustment of nctile to accomodate
              + if nctile is given by the user, there will be a
                    re-adjustment of ncsize to accomodate

    @param onctile (int): number of cores per node
    @param oncnode (int): number of nodes
    @param oncsize (int): total number of cores asked for in the CAS
         file
    @param ncruns (int): allows a number of CAS files to be placed in the same
         queue and run in parallel as a single batch

    @return nctile (int): number of processors per node
    @return ncnode (int): actual number of nodes
    @return ncsize (int): actual value of processor numbers

    @note: ncsize = 0 is also supported.
    """
    # ~~ Default values ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    ncnode = 1
    if oncnode != '':
        ncnode = max(1, int(oncnode))
    if oncsize != '':
        ncsize = int(oncsize)

    # ~~ Special case of nctile ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    nctile = 1
    if onctile != '':
        nctile = max(1, int(onctile))
    elif ncnode > 1:
        if ncsize > 1:
            nctile = int(ncsize / ncnode)
        elif ncruns > 1:
            nctile = int(ncruns / ncnode)

    # ~~ Special case of batching ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if oncnode == '':
        # ~~> temporary measure before doing each run in parallel of one another
        ncnode = int(max(1, ncsize) / nctile)
        if ncnode * nctile < max(1, ncsize):
            ncnode = ncnode + 1
        # ~~> valid for runs in parallel of one another
        #ncnode = int( max( 1,ncsize ) * ncruns / nctile )
        #if ncnode * nctile < max( 1,ncsize ) * ncruns: ncnode = ncnode + 1

    if ncruns == 1:
    # ~~ Standard cases ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # If the command line options.nctile and options.ncnode are fixed
        if onctile != '' and oncnode != '':
            ncsize = ncnode * nctile
    # If options.ncsize is set, it will have priority over the others
        elif oncsize != '':
            # ncnode is an integer of nctile and ncsize is re-ajusted
            if onctile != '':
                ncnode = int(max(1, ncsize) / nctile)
                while ncnode * nctile < max(1, ncsize):
                    ncnode = ncnode + 1
            # nctile is an integer of ncnode and ncsize is re-ajusted
            if oncnode != '':
                nctile = int(max(1, ncsize) / ncnode)
                while ncnode * nctile < max(1, ncsize):
                    nctile = nctile + 1
            # local processor with 1 node and many cores
            if onctile == '' and oncnode == '':
                ncnode = 1
                nctile = max(1, ncsize)

    return nctile, ncnode, ncsize

def process_cas(cas_files, dico, frgb):
    """
    @brief
         Copying the cas_files list to cases list, after
         checking the languages and number of processors
         are consistent
    @param cas_files (list): list of CAS files
    @param dico (string): dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English

    @return cases (list): list of CAS files
    @return lang (int): language of the CAS file, 1: French; 2: English
    @return ncsize (int): number of processors
    """

    # ~~ Aquire CAS Files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    cases = []
    langs = []
    for cas_file in cas_files:

        #/!\ TODO: possible use of os.path.relpath()
        #     and comparison with os.getcwd()
        cas_file = path.realpath(cas_file)
        if not path.exists(cas_file):
            raise Exception([\
                      {'name':'process_cas',\
                        'msg':'inexistent CAS file: '+cas_file+ \
                        '\n     +> or you may have forgotten an option key in '\
                        'your command line'}])

        # ~~> extract keywords
        cas = read_cas(scan_cas(get_file_content(cas_file)), dico, frgb)

        # ~~> extract language and set extra keywords
        lang = get_cas_lang(cas, frgb)
        if lang == 1:
            cas = set_key_value('FICHIER DES PARAMETRES', cas, frgb,
                                path.basename(cas_file))
            cas = set_key_value('DICTIONNAIRE', cas, frgb,
                                path.normpath(frgb['DICO']))
        if lang == 2:
            cas = set_key_value('STEERING FILE', cas, frgb,
                                path.basename(cas_file))
            cas = set_key_value('DICTIONARY', cas, frgb,
                                path.normpath(frgb['DICO']))

        # ~~> Store the CAS File
        cases.append(cas)
        langs.append(lang)

    # ~~ Batching commonalities ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lang = langs[0]
    ncsize = get_ncsize(cases[0], dico, frgb)
    for cas_file, case, lng in zip(cas_files, cases, langs):
        if ncsize != get_ncsize(case, dico, frgb):
            raise Exception([\
                  {'name':'process_cas',\
                   'msg':'batched CAS files should have same NCSIZE '+\
                         str(ncsize)+' != '+path.basename(cas_file)}])
        if lang != lng:
            raise Exception([\
                  {'name':'process_cas',
                   'msg':'batched CAS files should have same LANGUAGE '+\
                         str(lang)+' != '+path.basename(cas_file)}])

    # ~~ For Information ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if lang == 1:
        print('     +> simulation en Francais')
    if lang == 2:
        print('     +> running in English')

    return cases, lang, ncsize


def process_tmp(cas_file):
    """
    @brief Format the current date and time into a string to make up the end
        part of the name of the temporary directory (when running a simulation)

    @param cas_file (string): name of the CAS file, making up the front part of
        the name of the temporary directory
    @return tmp_dir (string): complete name of the temporary directory where the
        simulation results will be written
    """
    # ~~ TMP Directory ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    tmp_dir = cas_file + '_' + strftime("%Y-%m-%d-%Hh%Mmin%Ss", localtime())
    return tmp_dir


def process_lit(cas, in_files, tmp_dir, ncsize, update, dico, frgb, use_link):
    """
    @brief Process all the input files except FORTRAN files.

    Copy the input files in the temporary folder if necessary,
    store the ascii file names that have to be split by partel.

    @param cas (string): name of the CAS file
    @param in_files (list): list of input files for the CAS
    @param tmp_dir (string): complete name of the temporary directory where
        the simulation results will be written
    @param ncsize (int): total number of processors
    @param update (boolean): whether to force the source
                             copying / re-compilation
    @param dico (string): dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English
    @param use_link (boolean): only create a link in the temporary folder
        or copy the input files

    @return section_name (string): path to the section ascii input file. This
        file has to be split by partel at the same time as the geometry file.
        To do so, partel needs to know its name, which is why it is returned
        by process_lit.
    @return zone_name (string): path to the zone ascii input file. This file
        has the same treatment as the one above.
    @return weir_name (string): path to the weir ascii input file. This file
        has the same treatment as the one above.
    """

    # ~~> exception report
    #  xcpt will accumulate all input troubles before reporting a more
    #     comprehensive list of possible errors
    xcpt = []
    #
    section_name = ' '
    zone_name = ' '
    weir_name = ' '
    #
    # ~~> loop over all (key,value) pairs of the CAS file
    #    and process those that are related to input file names
    #
    #    /!\ the FORTRAN file and its associated exe file are not included here
    #
    for key, val in zip(*cas[1]):
        if key in in_files:
            if in_files[key].split(';')[5][0:7] == 'FORTRAN':
                continue
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> checking presence of input files
            cref = val[0].strip("'\"")
            #  cref: is a file name, read as the value of a CAS keyword key
            #  if the requested input does not exist, append to the exceptions
            #  and carry on checking the other inputs.
            if not path.isfile(cref):
                xcpt.append({'name':'process_lit',\
                             'msg':'input file does not exist ( '+\
                                    path.basename(cref)+' ) for key '+key})
                continue
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> checking validity of default files
            crun = path.join(tmp_dir, in_files[key].split(';')[1])
            #  crun: is the default input name as set in the temporary directory
            #  if crun does not exists then cref is copied as crun again
            #  if cref is newer than crun then cref is copied as crun again
            if path.exists(crun) and not update:
                if not is_newer(crun, cref) == 1:
                    # ~~> further check are necessary depending on file type
                    if in_files[key].split(';')[5][0:7] == 'SELAFIN' or \
                        in_files[key].split(';')[5][0:5] == 'PARAL':
                        # ~~> check if all files are there
                        #    > while cref is one file, crun could have been
                        #      split already into multiple parallel files
                        found = True
                        for npsize in range(ncsize):
                            pll = crun+'{0:05d}-{1:05d}'.format(ncsize-1,
                                                                npsize)
                            if not path.isfile(pll):
                                found = False
                            elif not is_newer(pll, cref) == 1:
                                found = False
                        if found:
                            #    > no partioning is required and no re-copying
                            #      either
                            in_files[key] = \
                                    in_files[key].replace('SELAFIN', 'DONE')\
                                                 .replace('PARAL', 'DONE')
                            continue
                    elif in_files[key].split(';')[5][0:3] == 'CAS':
                        #    > force the copying of the CAS file for some reason
                        print('     re-copying: '+ crun)
                        put_file_content(crun, cas[0])
                        continue
                    else:
                        #    > you have passed all checks
                        #      you can ignore that file
                        print('        ignoring: '+ path.basename(cref)+' '\
                              + crun)
                        continue
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> files are otherwise copied (or linked)
            if use_link:
                print('         linking: '+ path.basename(cref)+' '+crun)
                symlink_file(path.join(getcwd(), cref), crun)
            else:
                print('         copying: '+ path.basename(cref)+' '+crun)
                shutil.copyfile(path.join(getcwd(), cref), crun)
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> last special treatment for some of the ASCII files
            if in_files[key].split(';')[3] == 'ASC':
                #    > extra requirement for PARTEL
                if in_files[key].split(';')[5][0:7] == 'SECTION':
                    section_name = path.basename(crun)
                if in_files[key].split(';')[5][0:5] == 'ZONES':
                    zone_name = path.basename(crun)
                if in_files[key].split(';')[5][0:5] == 'WEIRS':
                    value, defaut = \
                            get_key_word('TYPE DES SEUILS', cas, dico,
                                         frgb)
                    if value != []:
                        type_s = value[0]
                    else:
                        type_s = defaut[0]
                    if type_s == 2:
                        weir_name = path.basename(crun)
                    # /!\ will be copied regardeless ?
                    else:
                        in_files[key] = in_files[key].replace('WEIRS', 'PARAL')

    if xcpt != []:
        raise Exception(xcpt) # raise full report
    return section_name, zone_name, weir_name

def process_ecr(cas, out_files, cas_dir, sortiefile, ncsize):
    """
    @brief copies output files from the temporary folder to the CAS folder
        at the end of the simulation

    @param cas (string): name of the CAS file
    @param out_files (list): list of output files to be copied to the
        CAS directory
    @param cas_dir (string): name of the CAS directory
    @param tmp_dir (string): name of the temporary directory where
        the simulation results have been written
    @param sortiefile (string): ascii listing of the simulation
    @param ncsize (int): total number of processors
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return sortiefiles (list): list of output files for the CAS
    """

    xcpt = []                         # try all files for full report
    # ~~ copy output files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for key, val in zip(*cas[1]):
        if  key in out_files:
            if out_files[key].split(';')[5] == 'MULTI':    # POSTEL3D
                npsize = 1
                while 1:                              # HORIZONTAL SECTION FILES
                    cref = path.join(cas_dir,
                                     val[0].strip("'\"")\
                                     + '_{0:03d}'.format(npsize))
                    if path.isfile(cref):
                        base, ext = path.splitext(cref)
                        i = 0
                        # this would be an infinite loop only if you have an
                        # inifite number of files
                        while 1:
                            i = i + 1
                            if not path.isfile(base+'_old'+str(i)+ext):
                                break
                        shutil.move(cref, base+'_old'+str(i)+ext)
                    crun = out_files[key].split(';')[1]+\
                           '_{0:03d}'.format(npsize)
                    if not path.isfile(crun):
                        break
                    shutil.move(crun, cref)
                    print('        moving: '+ path.basename(cref))
                    npsize = npsize + 1
                npsize = 1
                while 1:                              # VERTICAL SECTION FILES
                    nptime = 1
                    v_file = out_files[key].split(';')[1]+\
                             '_{0:03d}'.format(npsize)+'-{0:03d}'.format(nptime)
                    if not path.isfile(v_file):
                        break
                    while 1:
                        cref = path.join(cas_dir,
                                         val[0].strip("'\"")+\
                                         '_{0:03d}'.format(npsize)+\
                                         '-{0:03d}'.format(nptime))
                        if path.isfile(cref):
                            base, ext = path.splitext(cref)
                            i = 0
                            # this would be an infinite loop only if you have an
                            # inifite number of files
                            while 1:
                                i = i + 1
                                if not path.isfile(base+'_old'+str(i)+ext):
                                    break
                            shutil.move(cref, base+'_old'+str(i)+ext)
                        crun = out_files[key].split(';')[1]\
                               + '_{0:03d}'.format(npsize)\
                               + '-{0:03d}'.format(nptime)
                        if not path.isfile(crun):
                            break
                        shutil.move(crun, cref) #shutil.copy2(crun,cref)
                        print('        moving: '+ path.basename(cref))
                        nptime = nptime + 1
                    npsize = npsize + 1
            # MAIN MODULE
            elif out_files[key].split(';')[5] == 'PARAL' and ncsize > 1:
                npsize = 0
                c_base, c_ext = path.splitext(val[0].strip("'\""))
                while 1:
                    cref = path.join(cas_dir,
                                     c_base\
                                     + '{0:05d}-{1:05d}'\
                                     .format(ncsize-1, npsize)\
                                     + c_ext)
                    if path.isfile(cref):
                        base, ext = path.splitext(cref)
                        i = 0
                        # this would be an infinite loop only if you have an
                        # inifite number of files
                        while 1:
                            i = i + 1
                            if not path.isfile(base+'_old'+str(i)+ext):
                                break
                        shutil.move(cref, base+'_old'+str(i)+ext)
                    crun = out_files[key].split(';')[1]+\
                             '{0:05d}-{1:05d}'.format(ncsize-1, npsize)
                    if not path.isfile(crun):
                        break
                    shutil.move(crun, cref) #shutil.copy2(crun,cref)
                    print('        moving: '+ path.basename(cref))
                    npsize = npsize + 1
            elif out_files[key].split(';')[5] == 'MULTI2':
                for crun in listdir('.'):
                    if crun.count(out_files[key].split(';')[1]) == 1:
                        new_crun = \
                           crun.lower()\
                               .replace(out_files[key].split(';')[1].lower(),
                                        val[0].strip("'\"").split('.')[0])
                        cref = path.join(cas_dir, new_crun) + \
                                         '.' + val[0].strip("'\"").split('.')[1]
                        if path.isfile(cref):
                            base, ext = path.splitext(cref)
                            i = 0
                            # this would be an infinite loop only if you have an
                            # inifite number of files
                            while 1:
                                i = i + 1
                                if not path.isfile(base+'_old'+str(i)+ext):
                                    break
                            shutil.move(cref, base+'_old'+str(i)+ext)
                        shutil.move(crun, cref)
                        print('        moving: '+ path.basename(cref))
            else:
                cref = path.join(cas_dir, val[0].strip("'\""))
                if path.isfile(cref):
                    base, ext = path.splitext(cref)
                    i = 0
                    # this would be an infinite loop only if you have an
                    # inifite number of files
                    while 1:
                        i = i + 1
                        if not path.isfile(base+'_old'+str(i)+ext):
                            break
                    shutil.move(cref, base+'_old'+str(i)+ext)
                crun = out_files[key].split(';')[1]
                if not path.isfile(crun):
                    xcpt.append({'name':'process_ecr',
                                 'msg':'did not create outfile: '+\
                                       path.basename(cref)+' ('+crun+')'})
                    continue
                shutil.move(crun, cref)
                print('        moving: '+ path.basename(cref))

    # ~~~ copy the sortie file(s) ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    sortiefiles = []
    if sortiefile != None:     # sortiefile.rstrip() != '':
        crun = path.basename(sortiefile)
        cref = path.join(cas_dir, sortiefile)
        if not path.isfile(crun):
            xcpt.append({'name':'process_ecr',
                         'msg':'did not create listing file: '+\
                               path.basename(cref)+' ('+crun+')'})
            raise Exception(xcpt) # raise full report
        shutil.copy(crun, cref)
        print('      copying: '+ path.basename(cref))
        sortiefiles.append(cref)

        # ~~~> If in parallel, also copy the slave log files
        # called PEnnnnn_xxxxx.log
        #    for slave x of n but for the last one called the sortie file
        if ncsize > 1:
            for i in range(ncsize-1):
                slavefile = 'PE{0:05d}-{1:05d}.LOG'.format(ncsize-1, i+1)
                base, ext = path.splitext(sortiefile)
                slogfile = base+'_p'+'{0:05d}'.format(i+1)+ext
                crun = slavefile
                cref = path.join(cas_dir, slogfile)
                if not path.isfile(crun):
                    xcpt.append({'name':'process_ecr',
                                 'msg':'could not find the listing file: '\
                                        + crun})
                    raise Exception(xcpt) # raise full report
                shutil.copy(crun, cref)
                print('      copying: '+ path.basename(cref))
                sortiefiles.append(cref)
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if xcpt != []:
        raise Exception(xcpt) # raise full report
    return sortiefiles

def process_artnim(cas, cas_dir, dico, frgb):
    """
    @brief Processes the instantaneous free-surface from Artemis
        results and outputs it in a file

    process_artnim calculates the instantaneaous free-surface value from
        Artemis results (FICHIER DES PHASES ET AMPLITUDES) so as to output
        animations of the free-surface evolution. It is done by runcode.py
        so that Artemis always outputs this file. It was not done in the
        Fortran because the amount of data needed for the calculation of the
        instantaneous free-surface values is huge: for each mesh node,
        it requires the phase and amplitude values for all directions and
        period values. Storing this in a Fortran array would be too costly
        so it was decided to store it in a file instead, and read it from
        python for the processing.

    @param cas (string): name of the CAS file
    @param cas_dir (string): name of the CAS directory
    @param dico (string): dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English

    @return file_name_wfs (string): file containing the time-series of
        free-surface values for Artemis
    """

    from pretel.transf_selafin import TransfSelafin
    # try all files for full report
    xcpt = []
    # ~~> Output to the prost process
    value, _ = get_key_word('FICHIER DE SURFACE LIBRE', cas, dico, frgb)
    if value == []:
        return ''
    print('     +> '+value[0].replace("'", ""))

    file_name_wfs = path.join(cas_dir, value[0].replace("'", ""))
    if path.isfile(file_name_wfs):
        base, ext = path.splitext(file_name_wfs)
        i = 0
        # this would be an infinite loop only if you have an
        # inifite number of files
        while 1:
            i = i + 1
            if not path.isfile(base+'_old'+str(i)+ext):
                break
        shutil.move(file_name_wfs, base+'_old'+str(i)+ext)

    # ~~> Input to the prost process
    value, _ = get_key_word('FICHIER DES PHASES ET AMPLITUDES',
                            cas, dico, frgb)
    if value != []:
        file_name_amp = path.join(cas_dir, value[0].replace("'", ""))
    if not path.isfile(file_name_amp):
        xcpt.append({'name':'process_artnim',
                     'msg':'could not find the file of amplitudes'\
                           'and phases.'})
        raise Exception(xcpt) # raise full report

    # ~~> Parameters
    tfrom = 2006.07
    key_time = 'PREMIER TEMPS DANS LE FICHIER DE SURFACE LIBRE'
    value, _ = get_key_word(key_time, cas, dico, frgb)
    if value != []:
        tfrom = float(value[0])
    tstep = 0.34
    value, _ = get_key_word('PAS DE TEMPS', cas, dico, frgb)
    if value != []:
        tstep = float(value[0])
    tstop = 2108.75
    value, _ = get_key_word('NOMBRE DE PAS DE TEMPS', cas, dico, frgb)
    if value != []:
        tstop = tfrom + int(value[0])*tstep

    # ~~> Processing the new file
    slf = TransfSelafin(file_name_amp, times=(tfrom, tstep, tstop))
    slf.calc_free_surface_from_artemis()
    slf.put_content(file_name_wfs)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    return file_name_wfs

def process_config(lang):
    """
    @brief Process the CONFIG file

    @param

    @return True when file is correctly filled

    """

    # ~~ create CONFIG ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    put_file_content('CONFIG', [repr(lang), '6', ''])
    return True

def process_executable(cas, pbin, plib, pobj, system, dico, frgb, trace,
                       bypass):
    """
    @brief Process the excecutable including:
        - checking the presence and the validity of the current executable
        - if necessary, copying the FORTRAN files in the temporary directory
        - if necessary, compiling the FORTRAN into the executable
        The background of this function sits where the CAS file is

    @param cas (string):  Everything that touches the CAS file.
    @param pbin (string): Location of the default executables
    @param plib (string): location of the associated libs (and cmdx files)
    @param pobj (string): location of the associated objs (and cmdo files)
    @param update (boolean): whether to force the source
           copying / re-compilation
    @param dico (string): name of the dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English
    @param trace:
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return exe_fort: name of the executable whether copied or compiled and a
    @return (boolean): logical whether updated (True) or not (i.e. ignored)

    @note even in case of coupling, the principal executable remains
    @note possible fortran files may or may not be associated with the
        principal code and may be files or directories
    @note If the executable exist, and that the user fortran files have not
        changed and that the system has not been recompiled, then the executable
        remains valid
    @note The name of the executable is taken to be based on the name defined
        by the user, i.e. the name of the PRINCI whether it is a file or a
        directory.
    @note
        > cas['wir'] is where the local executable will be (the temp directory)
        > cas['wrt'] is whether to force the update or not
        > cas['dir'] is where the CAS file is from
    @note
        - exe_file: The name of the default executable as well as the system
          preference for that file extension
        - ori_file: The user define name of the executable, based on the name of
          the FORTRAN FILE whether a file or a directory.
        - use_name,obj_name,f90_name,obj_cmd,exe_cmd
    """
    # ~~ exception error, if any
    mes = Messages(size=10)
    # ~~ saving current location
    curdir = getcwd()
    # ~~ principal code name
    code_name = cas['code']
    # ~~ default executable (no user defined fortran file(s)
    exe_file = path.join(pbin, code_name+system['sfx_exe'])
    if not path.exists(exe_file):
        raise Exception([\
             {'name':'process_executable',\
              'msg': '\nNot able to find your default executable: ' + \
                     exe_file + '\n' + \
                     '\n ... you have to compile this module at least: '+\
                     code_name}])

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> list possible user fortran files, including coupling
    #
    ori_fort = []
    value, _ = get_key_word('FICHIER FORTRAN', cas['cas'], dico, frgb)
    if value != []:
        ori_file = path.join(curdir, value[0].strip("'\""))
        if path.exists(ori_file):
            if path.isfile(ori_file):
                ori_fort.append(ori_file)
            else:
                for f in listdir(ori_file):
                    if path.isfile(path.join(ori_file, f)):
                        if f[0] == '.' or f[-1] == '~':
                            continue
                        ori_fort.append(path.join(ori_file, f))
        else: raise Exception([\
                  {'name':'process_executable',
                   'msg': '\nYou named a user fortran source in your CAS file '\
                          'but I cannot find it: ' + ori_file + '\n' + \
                          '\n ... you may wish to remove it.'}])
    for cplage in cas['with']:
        vplage, _ = get_key_word('FICHIER FORTRAN',
                                 cas['with'][cplage]['cas'], dico, frgb)
        if vplage != []:
            ori_file = path.join(curdir, vplage[0].strip("'\""))
            if path.exists(ori_file):
                if path.isfile(ori_file):
                    ori_fort.append(ori_file)
                else:
                    for f in listdir(ori_file):
                        if path.isfile(path.join(ori_file, f)):
                            if f[0] == '.' or f[-1] == '~':
                                continue
                            ori_fort.append(path.join(ori_file, f))

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> check relevance of the executable (assumed True to start with)
    #
    relevant = True
    #
    # ~~ case of user fortran
    if ori_fort != []:
        # wir_fort working sub-directory, locally contain all user fortran files
        wir_fort = path.join(cas['wir'], 'user_fortran')
        # use_file is the name of the local executable regardeless
        use_file = 'out_'+path.basename(path.splitext(ori_file)[0])+\
                  system['sfx_exe']
        exe_fort = path.join(cas['wir'], use_file)
        # ~~ check if compiltion is required
        if path.exists(exe_fort):
            # ~~ is the default executable exe_file newer than the
            #    local executable?
            if is_newer(exe_fort, exe_file) == 1:
                relevant = False
            # ~~ is(are) the source file(s) newer than the local executable?
            for ori_file in ori_fort:
                if is_newer(exe_fort, ori_file) == 1:
                    relevant = False
            # ~~ is(are) the local source file(s) newer than the source
            #    file(s)?
            for ori_file in ori_fort:
                if is_newer(path.join(wir_fort, path.basename(ori_file)),
                            ori_file) == 1:
                    relevant = False
            # ~~ is(are) the original source file(s) accounted for
            #    amongst the local source file(s) ?
            for ori_file in ori_fort:
                found = False
                for wir_file in listdir(wir_fort):
                    if path.basename(ori_file) == path.basename(wir_file):
                        found = True
                if not found:
                    relevant = False
            # ~~ is(are) the local source file(s) still relevant compared
            #     to the original source file(s) ?
            for wir_file in listdir(wir_fort):
                if path.splitext(wir_file)[1] != system['sfx_obj'] and \
                    path.splitext(wir_file)[1] != system['sfx_mod']:
                    found = False
                    for ori_file in ori_fort:
                        if path.basename(ori_file) == path.basename(wir_file):
                            found = True
                if not found:
                    relevant = False
        else:
            relevant = False
    #
    # ~~ without user fortran
    else:
    # ~~ default executable
        use_file = 'out_' + path.basename(exe_file)
        exe_fort = path.join(cas['wir'], use_file)
        # ~~ check if compiltion is required
        if path.exists(exe_fort):
            # ~~ is the default executable exe_file newer than the local
            #    executable?
            if is_newer(exe_fort, exe_file) == 1:
                relevant = False
        else:
            relevant = False

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> if relevant, no need to re-compile
    if relevant:
        print('        ignoring: '+exe_fort)
        return exe_fort, False

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> otherwise, copy the default executable
    if ori_fort == []:
        if path.exists(exe_fort):
            remove(exe_fort)
            print('     re-copying: '+path.basename(exe_file)+' '+exe_fort)
        else:
            print('         copying: '+path.basename(exe_file)+' '+exe_fort)
        shutil.copy2(exe_file, exe_fort)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> otherwise, remove user files
    else:
        print('  > requires re-compilation')
        # removing source files
        if path.exists(wir_fort):
            remove_directories(wir_fort)
        # removing the executable file
        if path.exists(exe_fort):
            remove(exe_fort)
        if path.exists(path.basename(exe_file)):
            remove(path.basename(exe_file))

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> ... and copying fortran file(s)
        print('        creating: '+ wir_fort)
        create_directories(wir_fort)
        for ori_file in ori_fort:
            print('         copying: '+ path.basename(ori_file)+' '+wir_fort)
            if path.isfile(ori_file):
                copy_file(ori_file, wir_fort)
            else:
                copy_files(ori_file, wir_fort)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> ... and compiling fortran file(s)
        # ~~ default command line for compilation of obects
        cmdo_file = path.join(pobj, code_name+'.cmdo')
        if not path.exists(cmdo_file):
            raise Exception([\
                 {'name':'process_executable',
                  'msg': '\nNot able to find your OBJECT command line: ' + \
                         cmdo_file + '\n' + \
                         '\n ... you have to compile this module at least: '+\
                         code_name}])
        obj_cmd = get_file_content(cmdo_file)[0]
        # ~~ make the keys portable (no full path)
        for k in trace:
            obj_cmd = obj_cmd.replace('['+k+']', path.normpath(trace[k]))
        # ~~ into local compilation
        chdir(wir_fort)
        print('  > compiling objs')
        # ~~ compilation one file at a time
        objs = []
        # Reordonning user fortran to compile module first
        # Are considered modules files beginning the letter m
        user_files = []
        tmp = []
        for f90 in sorted(listdir(wir_fort)):
            if path.isfile(f90):
                # /!\ TODO avoid using hard-coded explicit assumptions
                #             use get_principal_wrap_names(f90)[0], or better,
                # scan the local user tree
                if f90.lower()[0] == "m":
                    user_files.append(f90)
                else:
                    tmp.append(f90)
        user_files.extend(tmp)
        # Looping on ordered fortran files
        for f90 in user_files:
            print('         compiling: '+f90, end='')
            try:
                tail, code = mes.run_cmd(obj_cmd.replace('<f95name>', f90),
                                         bypass)
            except Exception as excpt:
                raise Exception([filter_message\
                     ({'name':'process_executable',
                       'msg':'something went wrong for no reason in '\
                             'executing:\n\n'+\
                             obj_cmd.replace('<f95name>', f90)+\
                             '\n\nPlease verify your compiler installation.'},
                      excpt, bypass)])
            if code != 0:
                raise Exception([\
                        {'name':'process_executable',
                         'msg':'could not compile your FORTRAN (runcode='+\
                               str(code)+').\n        '+tail}])
            print(' ... completed')
            objs.append(path.splitext(f90)[0]+system['sfx_obj'])
        # ~~ default command line for linkage into an executable
        cmdx_file = path.join(plib, code_name+'.cmdx')
        if not path.exists(cmdx_file):
            raise Exception([\
                     {'name':'process_executable',
                      'msg':'\nNot able to find your EXECUTE command line: '\
                            + cmdx_file + '\n'\
                            + '\n ... you have to compile this module '\
                            'at least: ' + code_name}])
        exe_cmd = get_file_content(cmdx_file)[0]
        # ~~ make the keys portable (no full path)
        for k in trace:
            exe_cmd = exe_cmd.replace('['+k+']', path.normpath(trace[k]))
        exe_cmd = exe_cmd.replace('<objs>', ' '.join(objs))\
                            .replace('<exename>', '"'+exe_fort+'"')
        try:
            tail, code = mes.run_cmd(exe_cmd, bypass)
        except Exception as excpt:
            raise Exception([filter_message(\
                  {'name':'process_executable',
                   'msg':'something went wrong for no reason. '\
                         'Please verify your external library installation.'},
                  excpt, bypass)])
        if code != 0:
            raise Exception([\
                  {'name':'process_executable',
                   'msg':'could not link your executable (runcode='+\
                         str(code)+').\n        '+tail}])
        print('         created: '+path.basename(exe_fort))
        shutil.copy2(exe_fort, curdir)

        # ~~ out of local compilation
        chdir(curdir)

    return exe_fort, True

def print_twice(pipe, ofile, last_line):

    """
    @brief Prints the listing data to both stdout and to the listing file

    @param pipe (string): the path of the pipe
    @param ofile (string): name of the output file
    @param last_line (string): name of the *.sortie listing file
    """

    # Utility subroutine to print listing data both to stdout
    # and to the listing file, accessed via the ofile handle
    lastlineempty = False        # JPG addition here as opposed to argument
    last_dat = b''
    for line in iter(pipe.readline, b''):
        dat = line.rstrip()
        # This IF statement just avoid printing a lot of blank lines
        # at the end of the run, before Python realises that the process
        # has stopped.
        if dat == b'':
            if not lastlineempty:
                print(dat.decode('utf-8'))
                if ofile != None:
                    # Write to sortiefile (if requested)
                    ofile.write(dat.decode('utf-8')+'\n')
                # Set to avoid printing multiple consecutive newlines
                lastlineempty = True
        else:
            lastlineempty = False
            print(dat.decode('utf-8'))
            if ofile != None:
                # Write to sortiefile (if requested)
                ofile.write(dat.decode('utf-8')+'\n')
            last_dat = dat

    last_line.append(last_dat)


