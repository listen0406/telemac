""" @author TELEMAC-MASCARET Consortium

    @brief Collection of run methods for runcode.py
"""

import threading
import shutil
from os import path, mkdir, chdir, sep
from subprocess import Popen, PIPE
from time import localtime, strftime
from execution.parserKeywords import scanDICO, getKeyWord, setKeyValue,\
                                     getIOFilesSubmit
from utils.files import getFileContent, putFileContent, removeDirectories,\
                        zipsortie, symlinkFile
from utils.messages import MESSAGES, filterMessage, banner
from execution.process import checkParaTilling, processCAS, processTMP,\
                              processLIT, processECR, processARTNIM,\
                              processCONFIG, processExecutable,\
                              print_twice
from execution.get import getMPICommand, getPartelCmd, getCONLIM,\
                          getGLOGEO, getGretelCmd, getHPCCommand,\
                          getHPCDepend, getFileFormat
from postel.parser_output import get_latest_output_files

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

def runPartition(partel, geom, fmtgeom, conlim, ncsize, bypass,
                 section_name, zone_name, weir_name, iPart):
    """
    @brief copies the partitions

    @param partel (string): the path of PARTEL
    @param geom (string): name of the geometry file
    @param fmtgeom (string): format of the geometry file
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
    @param iPart (int): type of partitionner, 1:metis; 2: scotch
    """

    if ncsize < 2:
        return True
    # ~~ split GEO, CONLIM, SECTIONS, ZONES and WEIR file ~~~~~~~~~~~~~~~~~
    print('\n... partitioning base files '\
            '(geo, conlim, sections, zones and weirs)')
    try:
        runPARTEL(partel, geom, fmtgeom, conlim, ncsize, bypass,
                  section_name, zone_name, weir_name, geom, fmtgeom, iPart)
    except Exception as e:
        raise Exception([filterMessage({'name':'runPartition'}, e, bypass)])

    return True

def runPARTEL(partel, par_file, fileFormat, conlim, ncsize, bypass,
              section_name, zone_name, weir_name, geom, fmtgeom, iPart):

    """
    @brief Runs PARTEL

    @param partel (string): the path of partel
    @param par_file (string): the name of the PARTEL file
    @param fileFormat (string): the format of the filee to partition
    @param conlim (string): the name of the *.cli file
    @param ncsize (int): the number of processors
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
    @param fmtgeom (string): format of the geometry file (serafin, serafind,
        med)
    @param iPart (int): type of partitionner, 1:metis; 2: scotch

    @return void
    """

    # TODO: You should check if the file exist and should be updated (or not)
    putFileContent('PARTEL.PAR',
                   [par_file, fileFormat, conlim, str(ncsize), str(iPart),
                    section_name, zone_name, weir_name, geom, fmtgeom, ''])
    parCmd = partel.replace('<partel.log>',
                            'partel_'+par_file+'.log').split(';')
    mes = MESSAGES(size=10)
    for p in parCmd:
        try:
            print('     +> '+p)
            tail, code = mes.runCmd(p, bypass)
        except Exception as e:
            raise Exception([filterMessage(\
                    {'name':'runPARTEL',
                     'msg':'something went wrong, I am not sure why. '\
                     'Here is the log:\n'\
                     + '\n'.join(getFileContent('partel_'+par_file+'.log'))
                    }, e, bypass)])
        if code != 0:
            raise Exception([\
                    {'name':'runPARTEL',
                     'msg':'Could not split your file '+par_file\
                     +' (runcode='+str(code)+') with the error as follows:'\
                     +'\n        '+tail\
                     +'\n        You may have forgotten to compile PARTEL '\
                     +'with the appropriate compiler directive'\
                     +'\n          (add -DHAVE_MPI to your cmd_obj in your '\
                     'configuration file).'\
                     +'\n\nHere is the log:\n'\
                     +'\n'.join(getFileContent('partel_'+par_file+'.log'))
                    }])
    return

def runCode(exe, sortiefile):

    """
    @brief runs the exe file

    @param exe (string): name of the exe file
    @param sortiefile (string): name of the *.sortie listing file

    @return True if no exception was raised or bypass is True
    """

    ofile = None
    lasterr = []
    lastout = []
    # If sortiefile is required, open it
    if sortiefile != None:
        ofile = open(sortiefile, "w")
    # Start process with command 'exe', and direct standard output and
    # standard error into PIPE (part of the Popen object called proc)
    proc = Popen(exe, bufsize=1024, stdout=PIPE, stderr=PIPE, shell=True)
    # Define a thread, t1, t2 that will execute the subroutine 'print_twice',
    # with the args given.
    t1 = threading.Thread(target=print_twice,
                          args=(proc.stdout, ofile, lastout))
    t2 = threading.Thread(target=print_twice,
                          args=(proc.stderr, ofile, lasterr))
    # Start the print_twice thread. This continues until
    # the stdout buffer is empty
    # (usually when the Telemac code has terminated)
    t1.start()
    t2.start()
    # Wait for t1, t2 to terminate before continuing
    t1.join()
    t2.join()
    # Close the sortiefile, if used
    if ofile:
        ofile.close()
    # Wait to make sure that the Telemac code really has terminated
    # Note: this is probably unnecessary, but done to make sure that
    #         a zero return code is returned, indicating successful completion.
    proc.wait()
    if proc.returncode != 0:
        raise Exception(\
          {'name':'runCode',
           'msg':'Fail to run\n'+exe \
                 +'\n'+'~'*18+'\n'+str(lasterr[0])+'\n'+'~'*18})
    return True

def runRecollection(gretel, cas, glogeo, fmtgeo, globnd, oFiles,
                    ncsize, bypass):

    """
    @brief Recollects the results

    @param gretel (string): the path of gredel
    @param cas (string): the name of the *.cas file
    @param glogeo (string): global geometry file (.geo)
    @param fmtgeo (string): format of the global geometry file
        (serafin, serafind, med)
    @param globnd (string): global boundary file (.cli)
    @param oFiles (list): list of the output files
    @param ncsize (int): the number of processors
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return True if there is only one processor or no exception was
        raised or bypass is True
    """

    if ncsize < 2:
        return True
    # ~~ aggregate output files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for k in cas[1][0]:
        if  k in oFiles:
            crun = oFiles[k].split(';')[1]
            tpe = oFiles[k].split(';')[5]
            if tpe[0:7] == 'SELAFIN':
                print('     collecting: '+ path.basename(crun))
                try:
                    fileFormat = getFileFormat(cas, k)
                    # We need nplan for gretel in med format
                    idx = -1
                    if "NUMBER OF HORIZONTAL LEVELS" in cas[1][0]:
                        idx = cas[1][0].index("NUMBER OF HORIZONTAL LEVELS")
                    if "NOMBRE DE PLANS HORIZONTAUX" in cas[1][0]:
                        idx = cas[1][0].index("NOMBRE DE PLANS HORIZONTAUX")
                    nplan = 0 if idx == -1 else cas[1][1][idx][0]
                    runGRETEL(gretel, crun, fileFormat, glogeo, fmtgeo, globnd,
                              ncsize, nplan, bypass)
                except Exception as e:
                    raise Exception([filterMessage(\
                              {'name':'runRecollection'}, e, bypass)])
            if tpe[0:6] == 'DELWAQ':
                print('     collecting: '+ path.basename(crun))
                try:
                    runGREDEL(gretel, crun, glogeo, tpe[6:], ncsize, bypass)
                except Exception as e:
                    raise Exception([filterMessage(\
                              {'name':'runRecollection'}, e, bypass)])
    return True

def runGRETEL(gretel, gre_file, fileFormat, geom, geoFormat, bnd,
              ncsize, nplan, bypass):

    """
    @brief Runs GRETEL, the functions that merges results

    @param gretel (string): the path of gredel
    @param gre_file (string): the name of the GRETEL file
    @param fileFormat (string): format of the GRETEL file
    @param geom (string): name of the geometry file
    @param geoFormat (string): format of the geometry file
    @param bnd (string): name of the boundary file
    @param ncsize (int): number of processors
    @param nplan (int): number of vertical layers
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return None
    """

    # ~~ Run GRETEL ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    gretel_par = 'gretel_'+gre_file+'.par'
    gretel_log = 'gretel_'+gre_file+'.log'
    putFileContent(gretel_par,
                   [geom, geoFormat, bnd, gre_file,
                    fileFormat, str(ncsize), str(nplan)])
    mes = MESSAGES(size=10)
    cmd = '%s < %s >> %s'%(gretel, gretel_par, gretel_log)
    try:
        tail, code = mes.runCmd(cmd, bypass)
    except Exception as e:
        raise Exception([filterMessage(\
                    {'name':'runGRETEL',
                     'msg':'something went wrong, I am not sure why. '\
                             'Here is the log:\n'\
                             +'\n'.join(getFileContent(gretel_log))
                    }, e, bypass)])
    if code != 0:
        raise Exception([\
                {'name':'runGRETEL',
                 'msg':'Could not split your file '+gre_file\
                         +' (runcode='+str(code)+') with the error as follows:'\
                         +'\n        '+tail+'\n\nHere is the log:\n'\
                         +'\n'.join(getFileContent(gretel_log))
                }])
    return

def runGREDEL(gredel, gredel_file, geom, gredel_type, ncsize, bypass):

    """
    @brief Runs GREDEL, the functions that merge Delwaq results

    @param gredel (string): the path of gredel
    @param gredel_file (string): the name of the GREDEL file
    @param geom (string): the name of the geometry file
    @param gredel_type (string): XXX
    @param ncsize (int): the number of processors
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise

    @return None
    """

    # ~~ Change GRETEL into GREDEL ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    pg = path.dirname(gredel)
    _, eg = path.splitext(path.basename(gredel))
    gredel = path.join(pg, 'gredel' + gredel_type.lower() + '_autop' + eg)
    # ~~ Run GREDEL ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    putFileContent('gretel_'+gredel_file+'.par',
                   [geom, gredel_file, str(ncsize)])
    mes = MESSAGES(size=10)
    cmd = gredel+' < gretel_'+gredel_file+'.par >> gretel_'+gredel_file+'.log'
    try:
        tail, code = mes.runCmd(cmd, bypass)
    except Exception as e:
        raise Exception([filterMessage(\
          {'name':'runGREDEL',
           'msg':'something went wrong, I am not sure why. '\
                 'Please verify your compilation or the '\
                 'python script itself.'}, e, bypass)])
    if code != 0:
        raise Exception([\
          {'name':'runGREDEL',
           'msg':'Could not split your file (runcode='+str(code)+\
                 ').\n      '+gredel_file+'\n        '+tail}])
    return

def runCAS(cfgName, cfg, codeName, casNames, options):
    """
    @brief Runs the casFiles

      runCAS now takes in an array of casFiles, and if possible,
      run these in parallel of one another and as one job on a queue
      where the mpi_exec command do the parallelisation

    Notes:
      - casdir is where the CAS files are.
      - The hpccmd is unique. The mpicmd is not (unfortunately)

    @param cfgName (string): name of the configuration file
    @param cfg (dict): the contents of the *.cfg file stored as a dictionary
    @param codeName (string): name of the code to run
    @param casNames (list): names of the casFiles
    @param options (string): optional arguments

    @return (list): returns an empty list, or a list of *.sortie file
    """

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Read the main DICO File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    dicoFile = path.join(cfg['MODULES'][codeName]['path'], codeName+'.dico')
    if not path.exists(dicoFile):
        raise Exception([{'name':'runCAS',
                          'msg':'could not find the DICO file: '+dicoFile}])
    print('\n... reading the main module dictionary')
    frgb, dico = scanDICO(dicoFile)
    iFS, oFS = getIOFilesSubmit(frgb, dico)
    #> MODFiles avoids duplication of dico parsing
    MODFiles = {codeName:{'frgb':frgb, 'iFS':iFS, 'oFS':oFS, 'dico':dico}}
    # ~~> structural assumptions
    pbin = path.join(cfg['root'], 'builds', cfgName, 'bin')
    pobj = cfg['MODULES'][codeName]['path'].replace(\
           path.join(cfg['root'], 'sources'),
           path.join(cfg['root'], 'builds', cfgName, 'obj'))
    plib = path.join(cfg['root'], 'builds', cfgName, 'lib')

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Acquiring all CAS file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to copy the correct CAS files and get
    #       the LIT files
    #     - if options.run, to get to the FORTRAN FILE for compilation
    #     - if options.compileonly, same as options.run
    #     - if options.merge, to get the ECR files and associated ncsize
    print('\n... processing the main CAS file(s)')
    try:
        cases, lang, ncsize = processCAS(casNames,
                                         MODFiles[codeName]['dico'],
                                         MODFiles[codeName]['frgb'])
    except Exception as e:
        raise Exception([filterMessage({'name':'runCAS'}, e, options.bypass)])
    CASFiles = {}
    # ~~ Find a common root to all CAS files ~~~~~~~~~~~~~~~~~~~~~
    # /!\ in case of multiple CAS files, all CAS files have to leave
    # at the same address
    casdir = ''
    for cas, casName in zip(cases, casNames):
        name = path.basename(casName)
        if casdir == '':
            casdir = path.dirname(path.realpath(casName))
        elif casdir != path.dirname(path.realpath(casName)):
            raise Exception([\
                {'name':'runCAS',
                 'msg':'Location of more than one CAS file '\
                       'is not common to all:'\
                       '     +> you should have all your CAS '\
                       'files within the same directory'}])
        CASFiles.update({name:{'code':codeName, 'cas':cas, 'dir':casdir}})
    ncruns = len(CASFiles)

    # /!\ options.mpi is True only if you are in your second call,
    # within the HPC queue; you have already used up your HPC credits
    if options.mpi and 'HPC' in cfg:
        cfg['HPC'] = {}
    # /!\ hpcpass is True only if you are in your first call and
    # you intend to do a second call with the same configuration
    hpcpass = False
    if cfg['HPC'] != {}:
        hpcpass = ('PYCODE' in cfg['HPC'])

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to know where to copy the LIT files into
    #     - if options.run, to run
    #     - if options.compileonly, same as options.run
    #     - if options.merge, to know where to copy the ECR file from
    # Outputs ...
    #     > the full name of the sortie file without extension,
    #        in CASFiles[name]['sortie']
    #     > wdir same as above but would be reset with -w option
    #     > CASFiles[name]['wir'] is where the local executable will be
    #     > CASFiles[name]['wrt'] is whether to force the update or not
    #     > CASFiles[name]['dir'] is where the CAS file is from
    print('\n... handling temporary directories')
    for name in CASFiles:
        # ~~> default temporary directory name
        # /!\ includes date/time in the name
        TMPDir = processTMP(CASFiles[name]['dir']+sep+name)
        wdir = TMPDir
        CASFiles[name].update({'wir':wdir, 'wrt':False, 'sortie':TMPDir})
        # ~~> user defined directory name
        if options.wDir != '':
            if ncruns == 1:
                wdir = path.join(CASFiles[name]['dir'], options.wDir)
            else:
                wdir = path.join(CASFiles[name]['dir'],
                                 path.basename(options.wDir)+'_'+name)
            CASFiles[name]['wir'] = wdir
        # ~~> dealing with the temporary directory
        if not path.exists(wdir):
            mkdir(wdir)
            CASFiles[name]['wrt'] = True

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Read the included CAS File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to include coupling code files in LIT
    #     - if options.run, to run in coupled mode ?? may not need to
    #       know that ??
    #     - if options.compileonly, to aggregate FORTRAN FILEs
    #     - if options.merge, to include coupling code files in ECR
    print('\n... checking coupling between codes')
    for name in CASFiles:
        cplages, defaut = getKeyWord('COUPLING WITH', CASFiles[name]['cas'],
                                     MODFiles[CASFiles[name]['code']]['dico'],
                                     MODFiles[CASFiles[name]['code']]['frgb'])
        CASFiles[name].update({'with':{}})

        #/!\ having done the loop this way it will not check for DELWAQ
        for cplage in cplages:
            for mod in cfg['MODULES']:
                if mod in cplage.lower():

                    # ~~~~ Extract the CAS File name ~~~~~~~~~~~~~~~~~~~~~~~
                    casNamePlage, defaut = getKeyWord(\
                              mod.upper()+' STEERING FILE',
                              CASFiles[name]['cas'],
                              MODFiles[CASFiles[name]['code']]['dico'],
                              MODFiles[CASFiles[name]['code']]['frgb'])
                    if casNamePlage == []:
                        casNamePlage = defaut[0]
                    else:
                        casNamePlage = casNamePlage[0].strip("'\"")
                    casNamePlage = path.join(CASFiles[name]['dir'],
                                             casNamePlage)
                    if not path.isfile(casNamePlage):
                        raise Exception([\
                            {'name':'runCAS',
                             'msg':'missing coupling CAS file for '+mod+': '+\
                                   casNamePlage}])

                    # ~~~~ Read the DICO File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                    if mod not in MODFiles:
                        dicoFilePlage = path.join(cfg['MODULES'][mod]['path'],
                                                  mod+'.dico')
                        if not path.exists(dicoFilePlage):
                            raise Exception([\
                                 {'name':'getDICO',
                                  'msg':'could not find the DICO file: '+\
                                        dicoFilePlage}])
                        frgbPlage, dicoPlage = scanDICO(dicoFilePlage)
                        iFSPlage, oFSPlage = getIOFilesSubmit(frgbPlage,
                                                              dicoPlage)
                        MODFiles.update({mod:{'frgb':frgbPlage,
                                              'iFS':iFSPlage,
                                              'oFS':oFSPlage,
                                              'dico':dicoPlage}})

                    # ~~ Read the coupled CAS File ~~~~~~~~~~~~~~~~~~~~~~~~~
                    casPlage, l, n = processCAS([casNamePlage],
                                                MODFiles[mod]['dico'],
                                                MODFiles[mod]['frgb'])
                    CASFiles[name]['with'].update({
                        casNamePlage:{'code':mod,
                                      'cas':casPlage[0]}})

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Common behaviours for all CAS files ~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to copy the correct CAS files once ncsize
    #       updated
    #     - if options.run, to re-copy the correct CAS file
    #     - if options.merge, to get ncsize but no need to copy
    #        correct CAS file anymore
    # Outputs ...
    #     > nctile, ncnode, ncsize
    #     > lang, casdir
    print('\n... checking parallelisation')
    nctile, ncnode, ncsize = checkParaTilling(options.nctile, options.ncnode,
                                              options.ncsize, ncruns, ncsize)
    if cfg['MPI'] != {}:
        ncsize = max(1, ncsize)
    elif ncsize > 1:
        raise Exception([\
              {'name':'runCAS',
               'msg':'parallel inconsistency: ' \
               '\n     +> you may be using an inappropriate configuration: '\
               +cfgName+ \
               '\n     +> or may be wishing for scalar mode while setting to '\
               +str(ncsize)+' processors'}])
    if cfg['MPI'] == {}:
        ncsize = 0        #TODO: check if this is still useful
    # ~~ Forces keyword if parallel ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # /!\ in case of multiple CAS files, you have to have the same ncsize
    if lang == 1:
        proc_parall = 'PROCESSEURS PARALLELES'
    elif lang == 2:
        proc_parall = 'PARALLEL PROCESSORS'
    # Adding the number of processors in the cas file
    for name in CASFiles:
        CASFiles[name]['cas'] = \
            setKeyValue(proc_parall, CASFiles[name]['cas'],
                        MODFiles[CASFiles[name]['code']]['frgb'], ncsize)
        # Adding in coupled cas file as well
        for modcasname in CASFiles[name]['with']:
            tmp = MODFiles[CASFiles[name]['with'][modcasname]['code']]['frgb']
            setKeyValue(proc_parall, CASFiles[name]['with'][modcasname]['cas'],
                        tmp, ncsize)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling all input files (PART I) ~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, obvisouly this is PART I of the
    #        main file pre-processing
    #     - if options.compileonly, you also need to copy the FORTRAN FILE
    # This does not include the processing of the Fortran file(s) and associated
    #  compilation
    #
    section_name = ' '
    zone_name = ' '
    weir_name = ' '
    if not options.merge and not options.run and not hpcpass:
        print('\n... first pass at updating all input files')
        for name in CASFiles:
            # >>> Placing yourself where the CAS File is
            chdir(CASFiles[name]['dir'])
            # >>> Copy INPUT files into wdir
            try:
                section_name, zone_name, weir_name = processLIT(\
                    CASFiles[name]['cas'],
                    MODFiles[CASFiles[name]['code']]['iFS'],
                    CASFiles[name]['wir'], ncsize, CASFiles[name]['wrt'],
                    MODFiles[CASFiles[name]['code']]['dico'],
                    MODFiles[CASFiles[name]['code']]['frgb'], options.use_link)
                # Adding section name to CAS file information as the coupled
                # module might have sections and zones as well
                CASFiles[name]['section'] = section_name
                CASFiles[name]['zone'] = zone_name
                CASFiles[name]['weir'] = weir_name
            except Exception as e:
                raise Exception([filterMessage({'name':'runCAS'},
                                               e, options.bypass)])
            for cplage in CASFiles[name]['with']:
                try:
                    section_name, zone_name, weir_name = processLIT(\
                        CASFiles[name]['with'][cplage]['cas'],
                        MODFiles[CASFiles[name]['with'][cplage]['code']]['iFS'],
                        CASFiles[name]['wir'], ncsize, CASFiles[name]['wrt'],
                        MODFiles[CASFiles[name]['code']]['dico'],
                        MODFiles[CASFiles[name]['code']]['frgb'],
                        options.use_link)
                    CASFiles[name]['with'][cplage]['section'] = section_name
                    CASFiles[name]['with'][cplage]['zone'] = zone_name
                    CASFiles[name]['with'][cplage]['weir'] = weir_name
                except Exception as e:
                    raise Exception([filterMessage({'name':'runCAS'},
                                                   e, options.bypass)])
            # >>> Placing yourself into the wdir
            chdir(CASFiles[name]['wir'])
            # >>> Creating LNG file
            processCONFIG(lang)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the executables ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.run, obvisouly this is the main executable to run
    #     - if options.compileonly, obvisouly this is the main
    #        executable to create
    #     - if you are in your first pass of two of the HPC configuration,
    #        as you may need to update the name in the STDIN script
    if not options.merge and not options.split and not hpcpass:
        print('\n... checking the executable')
        for name in CASFiles:
            # >>> Placing yourself where the CAS is
            chdir(CASFiles[name]['dir'])
            try:
                CASFiles[name]['exe'], _ = processExecutable(\
                    CASFiles[name], pbin, plib, pobj, cfg['SYSTEM'],
                    MODFiles[CASFiles[name]['code']]['dico'],
                    MODFiles[CASFiles[name]['code']]['frgb'],
                    cfg['TRACE'], options.bypass)
            except Exception as e:
                raise Exception([filterMessage(\
                      {'name':'runCAS',
                       'msg':'failed to compile'}, e, options.bypass)])
            CASFiles[name]['run'] = CASFiles[name]['exe']

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the MPI command ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, for PARTEL that could be used in parallel
    #     - if options.run, obvisouly this is the main executable to run
    # Note: the mpicmd is unique and run once
    if not options.merge and not hpcpass:
        if cfg['MPI'] != {}:
            print('\n... modifying run command to MPI instruction')
            # ~~> MPI host file provided through the command line
            if options.hosts != '':
                if 'HOSTS' in cfg['MPI']:
                    cfg['MPI']['HOSTS'] = options.hosts.replace(':', ' ')
                else:
                    cfg['MPI'].update({'HOSTS':options.hosts.replace(':', ' ')})
            # ~~> MPI host file ( may be re-written by the HPC INFILE script )
            hostfile = cfg['MPI']['HOSTFILE']
            hosts = []
            n = 0
            while n < ncsize:
                for i in cfg['MPI']['HOSTS'].split():
                    hosts.append(i)
                    n += 1
                    if n == ncsize:
                        break
            # ~~> MPI Command line and options ( except <exename> )
            # /!\ cfg['MPI'] is also modified
            mpicmd = getMPICommand(cfg['MPI']).replace('<root>', cfg['root'])
            # mpi_exec supports: -n <ncsize> -wdir <wdir> <exename>
            mpicmd = mpicmd.replace('<ncsize>', str(ncsize))
            for name in CASFiles:
                # >>> Parallel execution configuration
                chdir(CASFiles[name]['wir'])
                mpi = mpicmd
                # ~~> filling in the blanks
                mpi = mpi.replace('<wdir>', CASFiles[name]['wir'])
                CASFiles[name]['mpi'] = mpi
                if not options.split:
                    CASFiles[name]['run'] = mpi.replace('<exename>',
                                                        CASFiles[name]['exe'])
                # ~~> no file handling necessary if hpcpass
                if hpcpass:
                    continue
                # ~~> Creating the HOST file
                putFileContent(hostfile, hosts)
                # ~~> Creating the PARA file
                putFileContent('PARAL',
                               [str(ncsize),
                                str(len(CASFiles[name]['wir']+sep)),
                                CASFiles[name]['wir']+sep, ''])

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Getting out if compile only ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if options.compileonly and not hpcpass:
        print('\n\n'+'~'*72+'\n')
        print('... Your simulation is ready for launch and you can now :\n')
        print('     +> re-run without option -x (--compileonly) '\
                'or with option --run\n')
        if cfg['MPI'] == {}:
            print('     +> or run the following command within '\
                    'each local subdirectory:')
            for name in CASFiles:
                work_dir = CASFiles[name]['wir']\
                           .replace(CASFiles[name]['dir'], '.')
                print('         -> in <'+work_dir+sep+'>'\
                      + ' run with EXE:'\
                      '\n                      '\
                      + path.basename(CASFiles[name]['exe']))
        else:
            print('     +> or run with MPI: ')
            for name in CASFiles:
                print('                      '+CASFiles[name]['run'])
        return []

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the PARTEL command and partitioning ~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to execute PARTEL if ncsize > 0
    #     - options.compileonly is out already
    if not options.merge and not options.run and ncsize > 0 and not hpcpass:
        print('\n... modifying run command to PARTEL instruction')
        for name in CASFiles:
            chdir(CASFiles[name]['wir'])
            # ~~> Path
            parcmd = getPartelCmd(pbin, cfg,
                                  CASFiles[name]).replace('<root>', cfg['root'])
            # >>> Add running command
            CASFiles[name].update({'par':parcmd})

            # ~~> Run PARTEL for the base files
            # (GEO,CONLIM,SECTIONS,ZONES,WEIRS)
            # Global CONLIM file
            CONLIM = getCONLIM(CASFiles[name]['cas'],
                               MODFiles[CASFiles[name]['code']]['iFS'])
            # Global GEO file
            GLOGEO, FMTGEO, GLOBND = getGLOGEO(\
                      CASFiles[name]['cas'],
                      MODFiles[CASFiles[name]['code']]['iFS'])
            section_name = CASFiles[name]['section']
            zone_name = CASFiles[name]['zone']
            weir_name = CASFiles[name]['weir']
            # Identify the partitioner to use for Partel
            part2int = {"'METIS'":1, "'SCOTCH'":2, "'PARMETIS'":3,
                        "'PTSCOTCH'":4}
            idx = -1
            if "PARTITIONING TOOL" in CASFiles[name]['cas'][1][0]:
                idx = CASFiles[name]['cas'][1][0].index("PARTITIONING TOOL")
            if "PARTITIONNEUR" in CASFiles[name]['cas'][1][0]:
                idx = CASFiles[name]['cas'][1][0].index("PARTITIONNEUR")
            # If the key in not in the steering file we use metis
            partitionner = CASFiles[name]['cas'][1][1][idx][0]
            iPart = 1 if idx == -1 else part2int[partitionner]
            try:
                runPartition(parcmd, GLOGEO, FMTGEO, CONLIM, ncsize,
                             options.bypass, section_name, zone_name,
                             weir_name, iPart)
            except Exception as e:
                raise Exception([filterMessage(\
                      {'name':'runCAS',
                       'msg':'Could not partition the base files for the '\
                             'following CAS file: '+name},
                      e, options.bypass)])
            # ~~> Copy partition for the other input files
            copyPartition(parcmd, CASFiles[name]['cas'], GLOGEO, FMTGEO, CONLIM,
                          MODFiles[CASFiles[name]['code']]['iFS'],
                          ncsize, False, section_name, zone_name, weir_name,
                          options.use_link, iPart)

            for cplage in CASFiles[name]['with']:
                cas_cpl = CASFiles[name]['with'][cplage]
                CONLIM = getCONLIM(cas_cpl['cas'],
                                   MODFiles[cas_cpl['code']]['iFS'])
                GLOGEO, FMTGEO, GLOBND = getGLOGEO(cas_cpl['cas'],
                                             MODFiles[cas_cpl['code']]['iFS'])
                section_name = cas_cpl['section']
                zone_name = cas_cpl['zone']
                weir_name = cas_cpl['weir']
                try:
                    runPartition(parcmd, GLOGEO, FMTGEO, CONLIM, ncsize,
                                 options.bypass, section_name, zone_name,
                                 weir_name, iPart)
                except Exception as e:
                    raise Exception([filterMessage(\
                          {'name':'runCAS',
                           'msg':'Could not partition the base files for the '\
                                 'CAS file couled with: '+name},
                          e, options.bypass)])
                # ~~> Copy partition for the other input files
                copyPartition(parcmd, cas_cpl['cas'], GLOGEO, FMTGEO, CONLIM,
                              MODFiles[cas_cpl['code']]['iFS'],
                              ncsize, False, section_name, zone_name, weir_name,
                              options.use_link, iPart)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Getting out if split only ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if options.split and not hpcpass:
        print('\n\n'+'~'*72+'\n')
        print('... Your simulation is almost ready for launch. '\
              'You need to compile your executable with the option '\
              '-x (--compileonly)\n')
        return []             # Split only: do not proceed any further

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling sortie file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Outputs ...
    #     > CASFiles.values()[0]['sortie']
    print('\n... handling sortie file(s)')
    if not options.sortieFile:
        for name in CASFiles:
            CASFiles[name]['sortie'] = None
    else:
        if options.merge:
            # try re-using existing/latest sortie file with same root name
            for name in CASFiles:
                output_dir = path.join(CASFiles[name]['wir'],
                                       path.basename(name))
                sortie_file = get_latest_output_files(output_dir)[0]
                CASFiles[name]['sortie'] = path.basename(sortie_file)
        else:
            # define the filename (basename) of the sortie file
            for name in CASFiles:
                CASFiles[name]['sortie'] = \
                          path.basename(CASFiles[name]['sortie'])+'.sortie'

    if not options.merge:
        print('\n\nRunning your simulation(s) :\n'+'~'*72+'\n')
    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Running the Executable ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - options.split is out already
    #     - options.compileonly is out already
    #     - if options.run, obvisouly this is the main run of the executable
    # Inputs ...
    #     - runcmd if options.hpc
    #     - CASFiles[name]['run'] and CASFiles[name]['sortie'] otherwise
        if cfg['HPC'] == {}:
            # /!\ This should be done in parallel when multiple CASFiles
            for name in CASFiles:
                chdir(CASFiles[name]['wir'])
                print('\n\n'+CASFiles[name]['run']+'\n\n')
                # ~~> added banner - TODO: add RELEASE to the dico
                #mod_file = MODFiles[CASFiles[name]['code']]
                #value, defaut = getKeyWord('RELEASE', CASFiles[name]['cas'],
                #                           mod_file['dico'], mod_file['frgb'])
                #if defaut != []:
                #    print('\n'.join(banner(CASFiles[name]['code']+\
                #            ' - '+defaut[0].lower())))
                # ~~> here you go run
                if not runCode(CASFiles[name]['run'], CASFiles[name]['sortie']):
                    raise Exception([filterMessage(\
                         {'name':'runCAS',
                          'msg':'Did not seem to catch that error...'})])

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the HPC before running ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.run, obvisouly this is the main executable to run
    # Inputs ...
    #     - ncsize, nctilem ncnode, wdir, casdir, options, codeName
    #     - cfg['HPC']['STDIN'] and cfg['MPI']['HOSTS']
    #     - CASFiles.values()[0]['sortie'] and CASFiles.values()[0]['exe']
    #     - CASFiles[name]['run']
    # Outputs ...
    #     > runcmd and putFileContent(stdinfile,)
        elif 'STDIN' not in cfg['HPC']:
            raise Exception([\
                  {'name':'runCAS',
                   'msg':'\nI would need the key hpc_stdin in you '\
                         'configuration so I can launch your simulation '\
                         'on the HPC queue.'}])
        else:
            jobID = ''
            # /!\ This is being done in parallel when multiple CASFiles
            for name in CASFiles:
                #if not hpcpass:
                chdir(CASFiles[name]['wir'])
                print('\n... modifying run command to HPC instruction')
                # ~~> HPC Command line launching runcode
                hpccmd = getHPCCommand(cfg['HPC']).replace('<root>',
                                                           cfg['root'])
                if not hpcpass:
                    hpccmd = hpccmd.replace('<wdir>', CASFiles[name]['wir'])
                else:
                    hpccmd = hpccmd.replace('<wdir>', CASFiles[name]['dir'])
                # ~~> HPC dependency between jobs
                hpcjob = getHPCDepend(cfg['HPC'])
                if hpcjob != '' and jobID != '' and hpcpass:
                    hpccmd = hpccmd + ' ' + hpcjob.replace('<jobid>', jobID)
                # ~~> HPC queueing script
                stdinfile = cfg['HPC']['STDIN'][0]    # only one key for now
                stdin = cfg['HPC']['STDIN'][1]
                if cfg['MPI'] != {}:
                    stdin = stdin.replace('<hosts>', cfg['MPI']['HOSTS'])
                stdin = stdin.replace('<root>', cfg['root'])
                stdin = stdin.replace('<configName>', cfgName)
                stdin = stdin.replace('<ncsize>', str(ncsize))
                stdin = stdin.replace('<nctile>', str(nctile))
                stdin = stdin.replace('<ncnode>', str(ncnode))
                stdin = stdin.replace('<email>', options.email)
                if ncruns == 1:
                    stdin = stdin.replace('<jobname>', options.jobname)
                else:
                    stdin = stdin.replace('<jobname>', name)
                time = strftime("%Y-%m-%d-%Hh%Mmin%Ss", localtime())
                stdin = stdin.replace('<time>', time)
                stdin = stdin.replace('<queue>', options.hpc_queue)
                stdin = stdin.replace('<walltime>', options.walltime)
                stdin = stdin.replace('<codename>', codeName)
                stdin = stdin.replace('\n ', '\n')
                if not hpcpass:
                    # /!\ HPC_STDIN in the TMP directory
                    stdin = stdin.replace('<wdir>', CASFiles[name]['wir'])
                else:
                    stdin = stdin.replace('<wdir>', CASFiles[name]['dir'])
                sortie = 'hpc-job.sortie'
                if options.sortieFile:
                    sortie = CASFiles[name]['sortie']
                stdin = stdin.replace('<sortiefile>', sortie)
                # ~~> Recreate the <mpi_exec> (option --hpc)
                if not hpcpass:
                    if 'exe' in CASFiles[name]:
                        stdin = stdin.replace('<exename>',
                                    path.basename(CASFiles[name]['exe']))
                    else:
                        stdin = stdin.replace('<exename>',
                                              CASFiles[name]['run'])
                    # /!\ serial mode
                    stdin = stdin.replace('<mpi_cmdexec>',
                                          CASFiles[name]['run'])
                # ~~> Recreate the runcode.py command
                else:
                    stdin = stdin.replace('<exename>', name)
                    runcmd = 'runcode.py ' + codeName + ' --mpi '
                    if options.configName != '':
                        runcmd = runcmd + ' -c ' + options.configName
                    if options.configFile != '':
                        runcmd = runcmd + ' -f ' + options.configFile
                    if options.rootDir != '':
                        runcmd = runcmd + ' -r ' + options.rootDir
                    runcmd = runcmd + ' -s '
                    if options.tmpdirectory:
                        runcmd = runcmd + ' -t '
                    runcmd = runcmd + ' -w ' + CASFiles[name]['wir']
                    runcmd = runcmd + ' --nctile ' + str(nctile)
                    runcmd = runcmd + ' --ncnode ' + str(ncnode)
                    runcmd = runcmd + ' --ncsize ' + str(ncsize)
                    if options.split:
                        runcmd = runcmd + ' --split '
                    if options.compileonly:
                        runcmd = runcmd + ' -x '
                    if options.merge:
                        runcmd = runcmd + ' --merge '
                    if options.run:
                        runcmd = runcmd + ' --run '
                    runcmd = runcmd + ' ' + name
                    stdin = stdin.replace('<py_runcode>', runcmd)
                # ~~> Write to HPC_STDIN
                #if not hpcpass:
                chdir(CASFiles[name]['wir'])
                putFileContent(stdinfile, stdin.split('\n'))

                # ~~> added banner
                mod_file = MODFiles[CASFiles[name]['code']]
                _, defaut = getKeyWord('RELEASE', CASFiles[name]['cas'],
                                       mod_file['dico'], mod_file['frgb'])
                print('\n'.join(banner(CASFiles[name]['code']+' - '+\
                      defaut[0].lower())))
                # ~~> here you go run
                if not runCode(hpccmd, sortie):
                    raise Exception([filterMessage(\
                          {'name':'runCAS',
                           'msg':'Did not seem to catch that error...'})])
                jobID = getFileContent(sortie)[0].strip()
                print('... Your simulation ('+name+\
                      ') has been launched through the queue.\n')
                if hpcpass:
                    print('    +> You need to wait for completion '\
                          'before checking on results.\n')
                else:
                    print('    +> You need to wait for completion before '\
                          're-collecting files using the option --merge\n')
            return []

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Getting out if run only ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #     - options.split and options.compileonly are out already
    if options.run:
        print('\n\n'+'~'*72+'\n')
        print('... Your simulation has been completed but you need to '\
              're-collect files using the option --merge\n')
        return []             # Run only: do not proceed any further

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the recollection ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    #     - options.split and options.compileonly and options run are
    #       out already
    if ncsize > 0:
        print('\n\n'+'~'*72+'\n')
        print('... merging separated result files\n')
        # ~~> Path
        execmd = getGretelCmd(pbin, cfg).replace('<root>', cfg['root'])
        # ~~> Run GRETEL
        for name in CASFiles:
            print('     +> '+name)
            chdir(CASFiles[name]['wir'])
            # Global GEO file
            cas = CASFiles[name]
            GLOGEO, FMTGEO, GLOBND = getGLOGEO(cas['cas'],
                                               MODFiles[cas['code']]['iFS'])
            runRecollection(execmd, cas['cas'], GLOGEO, FMTGEO, GLOBND,
                            MODFiles[cas['code']]['oFS'],
                            ncsize, options.bypass)
            for cplage in CASFiles[name]['with']:
                cas_cpl = CASFiles[name]['with'][cplage]
                GLOGEO, FMTGEO, GLOBND = getGLOGEO(cas_cpl['cas'],
                                             MODFiles[cas_cpl['code']]['iFS'])
                runRecollection(execmd, cas_cpl['cas'], GLOGEO, FMTGEO, GLOBND,
                                MODFiles[cas_cpl['code']]['oFS'],
                                ncsize, options.bypass)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling all output files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\n'+'~'*72+'\n')
    print('... handling result files\n')
    sortiefiles = []
    for name in CASFiles:
        print('     +> '+name)
        chdir(CASFiles[name]['wir'])
        # ~~> copying all primary result files
        cas = CASFiles[name]
        files = processECR(cas['cas'], MODFiles[cas['code']]['oFS'],
                           cas['dir'], cas['wir'],
                           cas['sortie'], ncsize, options.bypass)
        if options.sortieFile:
            sortiefiles.extend(files)
        # ~~> copying all coupled result files
        for cplage in cas['with']:
            cas_cpl = CASFiles[name]['with'][cplage]
            files = processECR(cas_cpl['cas'],
                               MODFiles[cas_cpl['code']]['oFS'],
                               cas['dir'], cas['wir'], None,
                               ncsize, options.bypass)
            if options.sortieFile:
                sortiefiles.extend(files)
        # ~~> zipping sortie files if necessary
        if not options.nozip and ncsize > 1 and options.sortieFile:
            zipsortie(sortiefiles[0])
        # ~~> post-processing the ARTEMIS animation file if necessary
        files = processARTNIM(cas['cas'], cas['dir'],
                              MODFiles[cas['code']]['dico'],
                              MODFiles[cas['code']]['frgb'])

    # ~~ Handling Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if options.tmpdirectory:
        chdir(casdir)
        for name in CASFiles:
            try:
                removeDirectories(CASFiles[name]['wir'])
            except Exception as e:
                print('\n\nWarning: Your operating system does not '\
                        'allow me to remove a directory\n\n')

    return sortiefiles

