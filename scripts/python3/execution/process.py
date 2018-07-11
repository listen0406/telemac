r""" @brief collection of processing methods for runcode.py
"""

from __future__ import print_function
import shutil
import sys
from time import localtime, strftime
from os import path, chdir, remove, listdir, getcwd
from execution.parserKeywords import scanCAS, readCAS, getCASLang,\
                                     getKeyWord, setKeyValue
from utils.files import symlinkFile, getFileContent,\
                        putFileContent, removeDirectories,\
                        createDirectories, isNewer,\
                        copyFiles, copyFile
from utils.messages import MESSAGES, filterMessage
from execution.get import getNCSIZE, getFileFormat

def checkParaTilling(onctile, oncnode, oncsize, ncruns, ncsize):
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

def processCAS(casFiles, dico, frgb):
    """
    @brief
         Copying the casFiles list to cases list, after
         checking the languages and number of processors
         are consistent
    @param casFiles (list): list of CAS files
    @param dico (string): dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English

    @return cases (list): list of CAS files
    @return lang (int): language of the CAS file, 1: French; 2: English
    @return ncsize (int): number of processors
    """

    # ~~ Aquire CAS Files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    cases = []
    langs = []
    for casFile in casFiles:

        #/!\ TODO: possible use of os.path.relpath()
        #     and comparison with os.getcwd()
        casFile = path.realpath(casFile)
        if not path.exists(casFile):
            raise Exception([\
                      {'name':'runCAS',\
                        'msg':'inexistent CAS file: '+casFile+ \
                        '\n     +> or you may have forgotten an option key in '\
                        'your command line'}])

        # ~~> extract keywords
        cas = readCAS(scanCAS(getFileContent(casFile)), dico, frgb)

        # ~~> extract language and set extra keywords
        lang = getCASLang(cas, frgb)
        if lang == 1:
            cas = setKeyValue('FICHIER DES PARAMETRES', cas, frgb,
                              path.basename(casFile))
            cas = setKeyValue('DICTIONNAIRE', cas, frgb,
                              path.normpath(frgb['DICO']))
        if lang == 2:
            cas = setKeyValue('STEERING FILE', cas, frgb,
                              path.basename(casFile))
            cas = setKeyValue('DICTIONARY', cas, frgb,
                              path.normpath(frgb['DICO']))

        # ~~> Store the CAS File
        cases.append(cas)
        langs.append(lang)

    # ~~ Batching commonalities ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lang = langs[0]
    ncsize = getNCSIZE(cases[0], dico, frgb)
    for cf, c, l in zip(casFiles, cases, langs):
        if ncsize != getNCSIZE(c, dico, frgb):
            raise Exception([\
                  {'name':'processCAS',\
                   'msg':'batched CAS files should have same NCSIZE '+\
                         str(ncsize)+' != '+path.basename(cf)}])
        if lang != l:
            raise Exception([\
                  {'name':'processCAS',
                   'msg':'batched CAS files should have same LANGUAGE '+\
                         str(lang)+' != '+path.basename(cf)}])

    # ~~ For Information ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if lang == 1:
        print('     +> simulation en Francais')
    if lang == 2:
        print('     +> running in English')

    return cases, lang, ncsize


def processTMP(casFile):
    """
    @brief Format the current date and time into a string to make up the end
        part of the name of the temporary directory (when running a simulation)

    @param casFile (string): name of the CAS file, making up the front part of
        the name of the temporary directory
    @return TMPDir (string): complete name of the temporary directory where the
        simulation results will be written
    """
    # ~~ TMP Directory ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    TMPDir = casFile + '_' + strftime("%Y-%m-%d-%Hh%Mmin%Ss", localtime())
    return TMPDir


def processLIT(cas, iFiles, TMPDir, ncsize, update, dico, frgb, use_link):
    """
    @brief Process all the input files except FORTRAN files.

    Copy the input files in the temporary folder if necessary,
    store the ascii file names that have to be split by partel.

    @param cas (string): name of the CAS file
    @param iFiles (list): list of input files for the CAS
    @param TMPDir (string): complete name of the temporary directory where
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
        by processLIT.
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
    for k, v in zip(*cas[1]):
        if k in iFiles:
            if iFiles[k].split(';')[5][0:7] == 'FORTRAN':
                continue
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> checking presence of input files
            cref = v[0].strip("'\"")
            #  cref: is a file name, read as the value of a CAS keyword k
            #  if the requested input does not exist, append to the exceptions
            #  and carry on checking the other inputs.
            if not path.isfile(cref):
                xcpt.append({'name':'processLIT',\
                             'msg':'input file does not exist ( '+\
                                    path.basename(cref)+' ) for key '+k})
                continue
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> checking validity of default files
            crun = path.join(TMPDir, iFiles[k].split(';')[1])
            #  crun: is the default input name as set in the temporary directory
            #  if crun does not exists then cref is copied as crun again
            #  if cref is newer than crun then cref is copied as crun again
            if path.exists(crun) and not update:
                if not isNewer(crun, cref) == 1:
                    # ~~> further check are necessary depending on file type
                    if iFiles[k].split(';')[5][0:7] == 'SELAFIN' or \
                        iFiles[k].split(';')[5][0:5] == 'PARAL':
                        # ~~> check if all files are there
                        #    > while cref is one file, crun could have been
                        #      split already into multiple parallel files
                        found = True
                        for npsize in range(ncsize):
                            pll = crun+'{0:05d}-{1:05d}'.format(ncsize-1,
                                                                npsize)
                            if not path.isfile(pll):
                                found = False
                            elif not isNewer(pll, cref) == 1:
                                found = False
                        if found:
                            #    > no partioning is required and no re-copying
                            #      either
                            iFiles[k] = iFiles[k].replace('SELAFIN', 'DONE')\
                                                 .replace('PARAL', 'DONE')
                            continue
                    elif iFiles[k].split(';')[5][0:3] == 'CAS':
                        #    > force the copying of the CAS file for some reason
                        print('     re-copying: '+ crun)
                        putFileContent(crun, cas[0])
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
                symlinkFile(path.join(getcwd(), cref), crun)
            else:
                print('         copying: '+ path.basename(cref)+' '+crun)
                shutil.copyfile(path.join(getcwd(), cref), crun)
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # ~~> last special treatment for some of the ASCII files
            if iFiles[k].split(';')[3] == 'ASC':
                #    > extra requirement for PARTEL
                if iFiles[k].split(';')[5][0:7] == 'SECTION':
                    section_name = path.basename(crun)
                if iFiles[k].split(';')[5][0:5] == 'ZONES':
                    zone_name = path.basename(crun)
                if iFiles[k].split(';')[5][0:5] == 'WEIRS':
                    value, defaut = getKeyWord('TYPE DES SEUILS', cas, dico,
                                               frgb)
                    if value != []:
                        type_s = value[0]
                    else:
                        type_s = defaut[0]
                    if type_s == 2:
                        weir_name = path.basename(crun)
                    # /!\ will be copied regardeless ?
                    else:
                        iFiles[k] = iFiles[k].replace('WEIRS', 'PARAL')

    if xcpt != []:
        raise Exception(xcpt) # raise full report
    return section_name, zone_name, weir_name

def processECR(cas, oFiles, CASDir, TMPDir, sortiefile, ncsize, bypass):
    """
    @brief copies output files from the temporary folder to the CAS folder
        at the end of the simulation

    @param cas (string): name of the CAS file
    @param oFiles (list): list of output files to be copied to the
        CAS directory
    @param CASDir (string): name of the CAS directory
    @param TMPDir (string): name of the temporary directory where
        the simulation results have been written
    @param sortiefile (string): ascii listing of the simulation
    @param ncsize (int): total number of processors
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return sortiefiles (list): list of output files for the CAS
    """

    xcpt = []                         # try all files for full report
    # ~~ copy output files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for k, v in zip(*cas[1]):
        if  k in oFiles:
            if oFiles[k].split(';')[5] == 'MULTI':    # POSTEL3D
                npsize = 1
                while 1:                              # HORIZONTAL SECTION FILES
                    cref = path.join(CASDir,
                                     v[0].strip("'\"")\
                                     + '_{0:03d}'.format(npsize))
                    if path.isfile(cref):
                        bs, es = path.splitext(cref)
                        i = 0
                        # this would be an infinite loop only if you have an
                        # inifite number of files
                        while 1:
                            i = i + 1
                            if not path.isfile(bs+'_old'+str(i)+es):
                                break
                        shutil.move(cref, bs+'_old'+str(i)+es)
                    crun = oFiles[k].split(';')[1]+'_{0:03d}'.format(npsize)
                    if not path.isfile(crun):
                        break
                    shutil.move(crun, cref) #shutil.copy2(crun,cref)
                    print('        moving: '+ path.basename(cref))
                    npsize = npsize + 1
                npsize = 1
                while 1:                              # VERTICAL SECTION FILES
                    nptime = 1
                    v_file = oFiles[k].split(';')[1]+\
                             '_{0:03d}'.format(npsize)+'-{0:03d}'.format(nptime)
                    if not path.isfile(v_file):
                        break
                    while 1:
                        cref = path.join(CASDir,
                                         v[0].strip("'\"")+\
                                         '_{0:03d}'.format(npsize)+\
                                         '-{0:03d}'.format(nptime))
                        if path.isfile(cref):
                            bs, es = path.splitext(cref)
                            i = 0
                            # this would be an infinite loop only if you have an
                            # inifite number of files
                            while 1:
                                i = i + 1
                                if not path.isfile(bs+'_old'+str(i)+es):
                                    break
                            shutil.move(cref, bs+'_old'+str(i)+es)
                        crun = oFiles[k].split(';')[1]\
                               + '_{0:03d}'.format(npsize)\
                               + '-{0:03d}'.format(nptime)
                        if not path.isfile(crun):
                            break
                        shutil.move(crun, cref) #shutil.copy2(crun,cref)
                        print('        moving: '+ path.basename(cref))
                        nptime = nptime + 1
                    npsize = npsize + 1
            # MAIN MODULE
            elif oFiles[k].split(';')[5] == 'PARAL' and ncsize > 1:
                npsize = 0
                cb, ce = path.splitext(v[0].strip("'\""))
                while 1:
                    cref = path.join(CASDir,
                                     cb\
                                     + '{0:05d}-{1:05d}'\
                                     .format(ncsize-1, npsize)\
                                     + ce)
                    if path.isfile(cref):
                        bs, es = path.splitext(cref)
                        i = 0
                        # this would be an infinite loop only if you have an
                        # inifite number of files
                        while 1:
                            i = i + 1
                            if not path.isfile(bs+'_old'+str(i)+es):
                                break
                        shutil.move(cref, bs+'_old'+str(i)+es)
                    crun = oFiles[k].split(';')[1]+\
                             '{0:05d}-{1:05d}'.format(ncsize-1, npsize)
                    if not path.isfile(crun):
                        break
                    shutil.move(crun, cref) #shutil.copy2(crun,cref)
                    print('        moving: '+ path.basename(cref))
                    npsize = npsize + 1
            elif oFiles[k].split(';')[5] == 'MULTI2':
                for crun in listdir('.'):
                    if crun.count(oFiles[k].split(';')[1]) == 1:
                        new_crun = crun.lower()\
                                       .replace(oFiles[k].split(';')[1].lower(),
                                                v[0].strip("'\"").split('.')[0])
                        cref = path.join(CASDir, new_crun) + \
                                         '.' + v[0].strip("'\"").split('.')[1]
                        if path.isfile(cref):
                            bs, es = path.splitext(cref)
                            i = 0
                            # this would be an infinite loop only if you have an
                            # inifite number of files
                            while 1:
                                i = i + 1
                                if not path.isfile(bs+'_old'+str(i)+es):
                                    break
                            shutil.move(cref, bs+'_old'+str(i)+es)
                        shutil.move(crun, cref)
                        print('        moving: '+ path.basename(cref))
            else:
                cref = path.join(CASDir, v[0].strip("'\""))
                if path.isfile(cref):
                    bs, es = path.splitext(cref)
                    i = 0
                    # this would be an infinite loop only if you have an
                    # inifite number of files
                    while 1:
                        i = i + 1
                        if not path.isfile(bs+'_old'+str(i)+es):
                            break
                    shutil.move(cref, bs+'_old'+str(i)+es)
                crun = oFiles[k].split(';')[1]
                if not path.isfile(crun):
                    xcpt.append({'name':'processECR',
                                 'msg':'did not create outfile: '+\
                                       path.basename(cref)+' ('+crun+')'})
                    continue
                shutil.move(crun, cref)
                print('        moving: '+ path.basename(cref))

    # ~~~ copy the sortie file(s) ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    sortiefiles = []
    if sortiefile != None:     # sortiefile.rstrip() != '':
        crun = path.basename(sortiefile)
        cref = path.join(CASDir, sortiefile)
        if not path.isfile(crun):
            xcpt.append({'name':'processECR',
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
                bs, es = path.splitext(sortiefile) # (path.basename(sortiefile))
                slogfile = bs+'_p'+'{0:05d}'.format(i+1)+es
                crun = slavefile
                cref = path.join(CASDir, slogfile)
                if not path.isfile(crun):
                    xcpt.append({'name':'processECR',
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

def processARTNIM(cas, CASDir, dico, frgb):
    """
    @brief Processes the instantaneous free-surface from Artemis
        results and outputs it in a file

    processARTNIM calculates the instantaneaous free-surface value from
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
    @param CASDir (string): name of the CAS directory
    @param dico (string): dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English

    @return fileNameWfs (string): file containing the time-series of
        free-surface values for Artemis
    """

    from pretel.transfSELAFIN import transfSELAFIN
    # try all files for full report
    xcpt = []
    # ~~> Output to the prost process
    value, _ = getKeyWord('FICHIER DE SURFACE LIBRE', cas, dico, frgb)
    if value == []:
        return ''
    print('     +> '+value[0].replace("'", ""))

    fileNameWfs = path.join(CASDir, value[0].replace("'", ""))
    if path.isfile(fileNameWfs):
        bs, es = path.splitext(fileNameWfs)
        i = 0
        # this would be an infinite loop only if you have an
        # inifite number of files
        while 1:
            i = i + 1
            if not path.isfile(bs+'_old'+str(i)+es):
                break
        shutil.move(fileNameWfs, bs+'_old'+str(i)+es)

    # ~~> Input to the prost process
    value, _ = getKeyWord('FICHIER DES PHASES ET AMPLITUDES',
                          cas, dico, frgb)
    if value != []:
        fileNameAmp = path.join(CASDir, value[0].replace("'", ""))
    if not path.isfile(fileNameAmp):
        xcpt.append({'name':'processARTNIM',
                     'msg':'could not find the file of amplitudes'\
                           'and phases.'})
        raise Exception(xcpt) # raise full report

    # ~~> Parameters
    tfrom = 2006.07
    key_time = 'PREMIER TEMPS DANS LE FICHIER DE SURFACE LIBRE'
    value, _ = getKeyWord(key_time, cas, dico, frgb)
    if value != []:
        tfrom = float(value[0])
    tstep = 0.34
    value, _ = getKeyWord('PAS DE TEMPS', cas, dico, frgb)
    if value != []:
        tstep = float(value[0])
    tstop = 2108.75
    value, _ = getKeyWord('NOMBRE DE PAS DE TEMPS', cas, dico, frgb)
    if value != []:
        tstop = tfrom + int(value[0])*tstep

    # ~~> Processing the new file
    slf = transfSELAFIN(fileNameAmp, times=(tfrom, tstep, tstop))
    slf.calcFreeSurfaceFromARTEMIS()
    slf.putContent(fileNameWfs)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #if xcpt != []: raise Exception(xcpt) # raise full report
    return fileNameWfs

def processCONFIG(lang):
    """
    @brief Process the CONFIG file

    @param

    @return True when file is correctly filled

    """

    # ~~ create CONFIG ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    putFileContent('CONFIG', [repr(lang), '6', ''])
    return True

def processExecutable(cas, pbin, plib, pobj, system, dico, frgb, trace, bypass):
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

    @return exeFort: name of the executable whether copied or compiled and a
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
        - exeFile: The name of the default executable as well as the system
          preference for that file extension
        - oriFile: The user define name of the executable, based on the name of
          the FORTRAN FILE whether a file or a directory.
        - useName,objName,f90Name,objCmd,exeCmd
    """
    # ~~ exception error, if any
    mes = MESSAGES(size=10)
    # ~~ saving current location
    curdir = getcwd()
    # ~~ principal code name
    codeName = cas['code']
    # ~~ default executable (no user defined fortran file(s)
    exeFile = path.join(pbin, codeName+system['sfx_exe'])
    if not path.exists(exeFile):
        raise Exception([\
             {'name':'processExecutable',\
              'msg': '\nNot able to find your default executable: ' + \
                     exeFile + '\n' + \
                     '\n ... you have to compile this module at least: '+\
                     codeName}])

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> list possible user fortran files, including coupling
    #
    oriFort = []
    value, _ = getKeyWord('FICHIER FORTRAN', cas['cas'], dico, frgb)
    if value != []:
        oriFile = path.join(curdir, value[0].strip("'\""))
        if path.exists(oriFile):
            if path.isfile(oriFile):
                oriFort.append(oriFile)
            else:
                for f in listdir(oriFile):
                    if path.isfile(path.join(oriFile, f)):
                        oriFort.append(path.join(oriFile, f))
        else: raise Exception([\
                  {'name':'processExecutable',
                   'msg': '\nYou named a user fortran source in your CAS file '\
                          'but I cannot find it: ' + oriFile + '\n' + \
                          '\n ... you may wish to remove it.'}])
    for cplage in cas['with']:
        vplage, _ = getKeyWord('FICHIER FORTRAN',
                               cas['with'][cplage]['cas'], dico, frgb)
        if vplage != []:
            oriFile = path.join(curdir, vplage[0].strip("'\""))
            if path.exists(oriFile):
                if path.isfile(oriFile):
                    oriFort.append(oriFile)
                else:
                    for f in listdir(oriFile):
                        if path.isfile(path.join(oriFile, f)):
                            oriFort.append(path.join(oriFile, f))

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> check relevance of the executable (assumed True to start with)
    #
    relevant = True
    #
    # ~~ case of user fortran
    if oriFort != []:
        # wirFort working sub-directory, locally contain all user fortran files
        wirFort = path.join(cas['wir'], 'user_fortran')
        # useFile is the name of the local executable regardeless
        useFile = 'out_'+path.basename(path.splitext(oriFile)[0])+\
                  system['sfx_exe']
        exeFort = path.join(cas['wir'], useFile)
        # ~~ check if compiltion is required
        if path.exists(exeFort):
            # ~~ is the default executable exeFile newer than the
            #    local executable?
            if isNewer(exeFort, exeFile) == 1:
                relevant = False
            # ~~ is(are) the source file(s) newer than the local executable?
            for oriFile in oriFort:
                if isNewer(exeFort, oriFile) == 1:
                    relevant = False
            # ~~ is(are) the local source file(s) newer than the source
            #    file(s)?
            for oriFile in oriFort:
                if isNewer(path.join(wirFort, path.basename(oriFile)),
                           oriFile) == 1:
                    relevant = False
            # ~~ is(are) the original source file(s) accounted for
            #    amongst the local source file(s) ?
            for oriFile in oriFort:
                found = False
                for wirFile in listdir(wirFort):
                    if path.basename(oriFile) == path.basename(wirFile):
                        found = True
                if not found:
                    relevant = False
            # ~~ is(are) the local source file(s) still relevant compared
            #     to the original source file(s) ?
            for wirFile in listdir(wirFort):
                if path.splitext(wirFile)[1] != system['sfx_obj'] and \
                    path.splitext(wirFile)[1] != system['sfx_mod']:
                    found = False
                    for oriFile in oriFort:
                        if path.basename(oriFile) == path.basename(wirFile):
                            found = True
                if not found:
                    relevant = False
        else:
            relevant = False
    #
    # ~~ without user fortran
    else:
    # ~~ default executable
        useFile = 'out_' + path.basename(exeFile)
        exeFort = path.join(cas['wir'], useFile)
        # ~~ check if compiltion is required
        if path.exists(exeFort):
            # ~~ is the default executable exeFile newer than the local
            #    executable?
            if isNewer(exeFort, exeFile) == 1:
                relevant = False
        else:
            relevant = False

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> if relevant, no need to re-compile
    if relevant:
        print('        ignoring: '+exeFort)
        return exeFort, False

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> otherwise, copy the default executable
    if oriFort == []:
        if path.exists(exeFort):
            remove(exeFort)
            print('     re-copying: '+path.basename(exeFile)+' '+exeFort)
        else:
            print('         copying: '+path.basename(exeFile)+' '+exeFort)
        shutil.copy2(exeFile, exeFort)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> otherwise, remove user files
    else:
        print('  > requires re-compilation')
        # removing source files
        if path.exists(wirFort):
            removeDirectories(wirFort)
        # removing the executable file
        if path.exists(exeFort):
            remove(exeFort)
        if path.exists(path.basename(exeFile)):
            remove(path.basename(exeFile))

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> ... and copying fortran file(s)
        print('        creating: '+ wirFort)
        createDirectories(wirFort)
        for oriFile in oriFort:
            print('         copying: '+ path.basename(oriFile)+' '+wirFort)
            if path.isfile(oriFile):
                copyFile(oriFile, wirFort)
            else:
                copyFiles(oriFile, wirFort)

    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ~~> ... and compiling fortran file(s)
        # ~~ default command line for compilation of obects
        cmdoFile = path.join(pobj, codeName+'.cmdo')
        if not path.exists(cmdoFile):
            raise Exception([\
                 {'name':'processExecutable',
                  'msg': '\nNot able to find your OBJECT command line: ' + \
                         cmdoFile + '\n' + \
                         '\n ... you have to compile this module at least: '+\
                         codeName}])
        objCmd = getFileContent(cmdoFile)[0]
        # ~~ make the keys portable (no full path)
        for k in trace:
            objCmd = objCmd.replace('['+k+']', path.normpath(trace[k]))
        # ~~ into local compilation
        chdir(wirFort)
        print('  > compiling objs')
        # ~~ compilation one file at a time
        objs = []
        # Reordonning user fortran to compile module first
        # Are considered modules files beginning the letter m
        user_files = []
        tmp = []
        for f90 in sorted(listdir(wirFort)):
            if path.isfile(f90):
                # /!\ TODO avoid using hard-coded explicit assumptions
                #             use getPrincipalWrapNames(f90)[0], or better,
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
                tail, code = mes.runCmd(objCmd.replace('<f95name>', f90),
                                        bypass)
            except Exception as e:
                raise Exception([filterMessage\
                     ({'name':'processExecutable',
                       'msg':'something went wrong for no reason in '\
                             'executing:\n\n'+\
                             objCmd.replace('<f95name>', f90)+\
                             '\n\nPlease verify your compiler installation.'},
                      e, bypass)])
            if code != 0:
                raise Exception([\
                        {'name':'processExecutable',
                         'msg':'could not compile your FORTRAN (runcode='+\
                               str(code)+').\n        '+tail}])
            print(' ... completed')
            objs.append(path.splitext(f90)[0]+system['sfx_obj'])
        # ~~ default command line for linkage into an executable
        cmdxFile = path.join(plib, codeName+'.cmdx')
        if not path.exists(cmdxFile):
            raise Exception([\
                     {'name':'processExecutable',
                      'msg':'\nNot able to find your EXECUTE command line: '\
                            + cmdxFile + '\n'\
                            + '\n ... you have to compile this module '\
                            'at least: ' + codeName}])
        exeCmd = getFileContent(cmdxFile)[0]
        # ~~ make the keys portable (no full path)
        for k in trace:
            exeCmd = exeCmd.replace('['+k+']', path.normpath(trace[k]))
        exeCmd = exeCmd.replace('<objs>', ' '.join(objs))\
                            .replace('<exename>', '"'+exeFort+'"')
        try:
            tail, code = mes.runCmd(exeCmd, bypass)
        except Exception as e:
            raise Exception([filterMessage(\
                  {'name':'processExecutable',
                   'msg':'something went wrong for no reason. '\
                         'Please verify your external library installation.'},
                  e, bypass)])
        if code != 0:
            raise Exception([\
                  {'name':'processExecutable',
                   'msg':'could not link your executable (runcode='+\
                         str(code)+').\n        '+tail}])
        print('         created: '+path.basename(exeFort))
        shutil.copy2(exeFort, curdir)

        # ~~ out of local compilation
        chdir(curdir)

    return exeFort, True

def copyPartition(partel, cas, geom, fmtgeom, conlim, iFiles, ncsize, bypass,
                  section_name, zone_name, weir_name, use_link, iPart):

    """
    @brief copies the partitions

    @param partel (string): the path of PARTEL
    @param cas (string): name of the *.cas file
    @param geom (string): name of the geometry file
    @param fmtgeom (string): format of the geometry file
    @param conlim (string): the name of the *.cli file
    @param iFiles (list): list of input files for the CAS
    @param ncsize (int): number of processors
    @param bypass (boolean): continue execution after exception was
      raised if True, kill the execution otherwise
    @param section_name (string): path to the section ascii input file. This
        file has to be split by partel at the same time as the geometry file.
        To do so, partel needs to know its name, which is why it is returned
        by processLIT.
    @param zone_name (string): path to the zone ascii input file. This file
        has the same treatment as the one above.
    @param weir_name (string): path to the weir ascii input file. This file
        has the same treatment as the one above.
    @param use_link (boolean): if True, do not copy the input files but create
        links to them in the temporary directory
    @param iPart (int): type of partitionner, 1:metis; 2: scotch

    @return True (earlier if there is only one processor)
    """

    if ncsize < 2:
        return True
    # ~~ split input files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n... splitting / copying other input files')
    for k in cas[1][0]:
        if k in iFiles:
            crun = iFiles[k].split(';')[1]
            if iFiles[k].split(';')[5][-4:] == 'GEOM':
                continue
            elif iFiles[k].split(';')[5][0:7] == 'SELAFIN':
                print('  partitioning: '+ path.basename(crun))
                try:
                    # Get the real name of the file to identify the format
                    # A better solution would be to find the definition of
                    # the format in the cas file
                    fileFormat = getFileFormat(cas, k)
                    runPARTEL(partel, crun, fileFormat, conlim, ncsize, bypass,
                              section_name, zone_name, weir_name, geom, fmtgeom,
                              iPart)
                except Exception as e:
                    raise Exception([filterMessage({'name':'copyPartition'},
                                                   e, bypass)])
            elif iFiles[k].split(';')[5][0:5] == 'PARAL':
                if use_link:
                    print('  duplilinking: '+ path.basename(crun))
                    for n in range(ncsize):
                        symlinkFile(crun,
                                    crun+('00000'+str(ncsize-1))[-5:]+\
                                    '-'+('00000'+str(n))[-5:])
                else:
                    print('    duplicating: '+ path.basename(crun))
                    for n in range(ncsize):
                        shutil.copy2(crun,
                                     crun+('00000'+str(ncsize-1))[-5:]+\
                                     '-'+('00000'+str(n))[-5:])

    return True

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
                    ofile.write(dat.decode('utf-8')+'\n')# Write to sortiefile (if requested)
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


