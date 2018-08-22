""" @author TELEMAC-MASCARET Consortium

    @brief Collection of run methods for runcode.py
"""
from __future__ import print_function
import threading
import shutil
from os import path, mkdir, chdir, sep
from subprocess import Popen, PIPE
from time import localtime, strftime
from execution.parser_keywords import scan_dico, get_key_word, set_key_value,\
                                     get_io_files_submit
from utils.files import get_file_content, put_file_content, remove_directories,\
                        zipsortie, symlink_file
from utils.messages import Messages, filter_message, banner
from execution.process import check_para_tilling, process_cas, process_tmp,\
                              process_lit, process_ecr, process_artnim,\
                              process_config, process_executable,\
                              print_twice
from execution.get import get_mpi_cmd, get_partel_cmd, get_conlim,\
                          get_glogeo, get_gretel_cmd, get_hpc_cmd,\
                          get_hpc_depend, get_file_format
from postel.parser_output import get_latest_output_files

def copy_partition(partel, cas, geom, fmtgeom, conlim, i_files, ncsize, bypass,
                   section_name, zone_name, weir_name, use_link, i_part):

    """
    @brief copies the partitions

    @param partel (string): the path of PARTEL
    @param cas (string): name of the *.cas file
    @param geom (string): name of the geometry file
    @param fmtgeom (string): format of the geometry file
    @param conlim (string): the name of the *.cli file
    @param i_files (list): list of input files for the CAS
    @param ncsize (int): number of processors
    @param bypass (boolean): continue execution after exception was
      raised if True, kill the execution otherwise
    @param section_name (string): path to the section ascii input file. This
        file has to be split by partel at the same time as the geometry file.
        To do so, partel needs to know its name, which is why it is returned
        by process_lit.
    @param zone_name (string): path to the zone ascii input file. This file
        has the same treatment as the one above.
    @param weir_name (string): path to the weir ascii input file. This file
        has the same treatment as the one above.
    @param use_link (boolean): if True, do not copy the input files but create
        links to them in the temporary directory
    @param i_part (int): type of partitionner, 1:metis; 2: scotch

    @return True (earlier if there is only one processor)
    """

    if ncsize < 2:
        return True
    # ~~ split input files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n... splitting / copying other input files')
    for k in cas[1][0]:
        if k in i_files:
            crun = i_files[k].split(';')[1]
            if i_files[k].split(';')[5][-4:] == 'GEOM':
                continue
            elif i_files[k].split(';')[5][0:7] == 'SELAFIN':
                print('  partitioning: '+ path.basename(crun))
                try:
                    # Get the real name of the file to identify the format
                    # A better solution would be to find the definition of
                    # the format in the cas file
                    file_format = get_file_format(cas, k)
                    run_partel(partel, crun, file_format, conlim, ncsize,
                               bypass, section_name, zone_name, weir_name, geom,
                               fmtgeom, i_part)
                except Exception as excpt:
                    raise Exception([filter_message({'name':'copy_partition'},
                                                    excpt, bypass)])
            elif i_files[k].split(';')[5][0:5] == 'PARAL':
                if use_link:
                    print('  duplilinking: '+ path.basename(crun))
                    for n in range(ncsize):
                        symlink_file(crun,
                                     crun+('00000'+str(ncsize-1))[-5:]+\
                                     '-'+('00000'+str(n))[-5:])
                else:
                    print('    duplicating: '+ path.basename(crun))
                    for n in range(ncsize):
                        shutil.copy2(crun,
                                     crun+('00000'+str(ncsize-1))[-5:]+\
                                     '-'+('00000'+str(n))[-5:])

    return True

def run_partition(partel, geom, fmtgeom, conlim, ncsize, bypass,
                  section_name, zone_name, weir_name, i_part):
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
        by process_lit.
    @param zone_name (string): path to the zone ascii input file. This file
        has the same treatment as the one above.
    @param weir_name (string): path to the weir ascii input file. This file
        has the same treatment as the one above.
    @param i_part (int): type of partitionner, 1:metis; 2: scotch
    """

    if ncsize < 2:
        return True
    # ~~ split GEO, g_conlim, SECTIONS, ZONES and WEIR file ~~~~~~~~~~~~~~~~~
    print('\n... partitioning base files '\
            '(geo, conlim, sections, zones and weirs)')
    try:
        run_partel(partel, geom, fmtgeom, conlim, ncsize, bypass,
                   section_name, zone_name, weir_name, geom, fmtgeom, i_part)
    except Exception as excpt:
        raise Exception([filter_message({'name':'run_partition'},
                                        excpt, bypass)])

    return True

def run_partel(partel, par_file, file_format, conlim, ncsize, bypass,
               section_name, zone_name, weir_name, geom, fmtgeom, i_part):

    """
    @brief Runs PARTEL

    @param partel (string): the path of partel
    @param par_file (string): the name of the PARTEL file
    @param file_format (string): the format of the filee to partition
    @param conlim (string): the name of the *.cli file
    @param ncsize (int): the number of processors
    @param bypass (boolean): continue execution after exception was
        raised if True, kill the execution otherwise
    @param section_name (string): path to the section ascii input file. This
        file has to be split by partel at the same time as the geometry file.
        To do so, partel needs to know its name, which is why it is returned
        by process_lit.
    @param zone_name (string): path to the zone ascii input file. This file
        has the same treatment as the one above.
    @param weir_name (string): path to the weir ascii input file. This file
        has the same treatment as the one above.
    @param fmtgeom (string): format of the geometry file (serafin, serafind,
        med)
    @param i_part (int): type of partitionner, 1:metis; 2: scotch

    @return void
    """

    # TODO: You should check if the file exist and should be updated (or not)
    put_file_content('PARTEL.PAR',
                     [par_file, file_format, conlim, str(ncsize), str(i_part),
                      section_name, zone_name, weir_name, geom, fmtgeom, ''])
    par_cmd = partel.replace('<partel.log>',
                             'partel_'+par_file+'.log').split(';')
    mes = Messages(size=10)
    for par in par_cmd:
        try:
            print('     +> '+par)
            tail, code = mes.run_cmd(par, bypass)
        except Exception as excpt:
            raise Exception([filter_message(\
                    {'name':'run_partel',
                     'msg':'something went wrong, I am not sure why. '\
                     'Here is the log:\n'\
                     + '\n'.join(get_file_content('partel_'+par_file+'.log'))
                    }, excpt, bypass)])
        if code != 0:
            raise Exception([\
                    {'name':'run_partel',
                     'msg':'Could not split your file '+par_file\
                     +' (runcode='+str(code)+') with the error as follows:'\
                     +'\n        '+tail\
                     +'\n        You may have forgotten to compile PARTEL '\
                     +'with the appropriate compiler directive'\
                     +'\n          (add -DHAVE_MPI to your cmd_obj in your '\
                     'configuration file).'\
                     +'\n\nHere is the log:\n'\
                     +'\n'.join(get_file_content('partel_'+par_file+'.log'))
                    }])
    return

def run_code(exe, sortiefile):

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
    # Define a thread, thread1, thread2 that will execute the subroutine
    # 'print_twice', with the args given.
    thread1 = threading.Thread(target=print_twice,
                               args=(proc.stdout, ofile, lastout))
    thread2 = threading.Thread(target=print_twice,
                               args=(proc.stderr, ofile, lasterr))
    # Start the print_twice thread. This continues until
    # the stdout buffer is empty
    # (usually when the Telemac code has terminated)
    thread1.start()
    thread2.start()
    # Wait for thread1, thread2 to terminate before continuing
    thread1.join()
    thread2.join()
    # Close the sortiefile, if used
    if ofile:
        ofile.close()
    # Wait to make sure that the Telemac code really has terminated
    # Note: this is probably unnecessary, but done to make sure that
    #         a zero return code is returned, indicating successful completion.
    proc.wait()
    if proc.returncode != 0:
        raise Exception(\
          {'name':'run_code',
           'msg':'Fail to run\n'+exe \
                 +'\n'+'~'*18+'\n'+str(lasterr[0])+'\n'+'~'*18})
    return True

def run_recollection(gretel, cas, glogeo, fmtgeo, globnd, o_files,
                     ncsize, bypass):

    """
    @brief Recollects the results

    @param gretel (string): the path of gredel
    @param cas (string): the name of the *.cas file
    @param glogeo (string): global geometry file (.geo)
    @param fmtgeo (string): format of the global geometry file
        (serafin, serafind, med)
    @param globnd (string): global boundary file (.cli)
    @param o_files (list): list of the output files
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
        if  k in o_files:
            crun = o_files[k].split(';')[1]
            tpe = o_files[k].split(';')[5]
            if tpe[0:7] == 'SELAFIN':
                print('     collecting: '+ path.basename(crun))
                try:
                    file_format = get_file_format(cas, k)
                    # We need nplan for gretel in med format
                    idx = -1
                    if "NUMBER OF HORIZONTAL LEVELS" in cas[1][0]:
                        idx = cas[1][0].index("NUMBER OF HORIZONTAL LEVELS")
                    if "NOMBRE DE PLANS HORIZONTAUX" in cas[1][0]:
                        idx = cas[1][0].index("NOMBRE DE PLANS HORIZONTAUX")
                    nplan = 0 if idx == -1 else cas[1][1][idx][0]
                    run_gretel(gretel, crun, file_format, glogeo, fmtgeo,
                               globnd, ncsize, nplan, bypass)
                except Exception as excpt:
                    raise Exception([filter_message(\
                              {'name':'run_recollection'}, excpt, bypass)])
            if tpe[0:6] == 'DELWAQ':
                print('     collecting: '+ path.basename(crun))
                try:
                    run_gredel(gretel, crun, glogeo, tpe[6:], ncsize, bypass)
                except Exception as excpt:
                    raise Exception([filter_message(\
                              {'name':'run_recollection'}, excpt, bypass)])
    return True

def run_gretel(gretel, gre_file, file_format, geom, geo_format, bnd,
               ncsize, nplan, bypass):

    """
    @brief Runs GRETEL, the functions that merges results

    @param gretel (string): the path of gredel
    @param gre_file (string): the name of the GRETEL file
    @param file_format (string): format of the GRETEL file
    @param geom (string): name of the geometry file
    @param geo_format (string): format of the geometry file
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
    put_file_content(gretel_par,
                     [geom, geo_format, bnd, gre_file,
                      file_format, str(ncsize), str(nplan)])
    mes = Messages(size=10)
    cmd = '%s < %s >> %s'%(gretel, gretel_par, gretel_log)
    try:
        tail, code = mes.run_cmd(cmd, bypass)
    except Exception as excpt:
        raise Exception([filter_message(\
                    {'name':'run_gretel',
                     'msg':'something went wrong, I am not sure why. '\
                             'Here is the log:\n'\
                             +'\n'.join(get_file_content(gretel_log))
                    }, excpt, bypass)])
    if code != 0:
        raise Exception([\
                {'name':'run_gretel',
                 'msg':'Could not split your file '+gre_file\
                         +' (runcode='+str(code)+') with the error as follows:'\
                         +'\n        '+tail+'\n\nHere is the log:\n'\
                         +'\n'.join(get_file_content(gretel_log))
                }])
    return

def run_gredel(gredel, gredel_file, geom, gredel_type, ncsize, bypass):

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
    path_gredel = path.dirname(gredel)
    _, ext_gredel = path.splitext(path.basename(gredel))
    gredel = path.join(path_gredel,
                       'gredel' + gredel_type.lower() + '_autop' + ext_gredel)
    # ~~ Run GREDEL ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    put_file_content('gretel_'+gredel_file+'.par',
                     [geom, gredel_file, str(ncsize)])
    mes = Messages(size=10)
    cmd = gredel+' < gretel_'+gredel_file+'.par >> gretel_'+gredel_file+'.log'
    try:
        tail, code = mes.run_cmd(cmd, bypass)
    except Exception as excpt:
        raise Exception([filter_message(\
          {'name':'run_gredel',
           'msg':'something went wrong, I am not sure why. '\
                 'Please verify your compilation or the '\
                 'python script itself.'}, excpt, bypass)])
    if code != 0:
        raise Exception([\
          {'name':'run_gredel',
           'msg':'Could not split your file (runcode='+str(code)+\
                 ').\n      '+gredel_file+'\n        '+tail}])
    return

def run_cas(cfgname, cfg, code_name, cas_names, options):
    """
    @brief Runs the cas_names

      run_cas now takes in an array of cas_names, and if possible,
      run these in parallel of one another and as one job on a queue
      where the mpi_exec command do the parallelisation

    Notes:
      - casdir is where the CAS files are.
      - The hpccmd is unique. The mpicmd is not (unfortunately)

    @param cfgname (string): name of the configuration file
    @param cfg (dict): the contents of the *.cfg file stored as a dictionary
    @param code_name (string): name of the code to run
    @param cas_names (list): names of the cas_names
    @param options (string): optional arguments

    @return (list): returns an empty list, or a list of *.sortie file
    """

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~~~ Read the main DICO File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    dico_file = path.join(cfg['MODULES'][code_name]['path'], code_name+'.dico')
    if not path.exists(dico_file):
        raise Exception([{'name':'run_cas',
                          'msg':'could not find the DICO file: '+dico_file}])
    print('\n... reading the main module dictionary')
    frgb, dico = scan_dico(dico_file)
    input_files, out_files = get_io_files_submit(frgb, dico)
    #> mod_files avoids duplication of dico parsing
    mod_files = {code_name:{'frgb':frgb,
                            'in_files':input_files,
                            'out_files':out_files,
                            'dico':dico}}
    # ~~> structural assumptions
    pbin = path.join(cfg['root'], 'builds', cfgname, 'bin')
    pobj = cfg['MODULES'][code_name]['path'].replace(\
           path.join(cfg['root'], 'sources'),
           path.join(cfg['root'], 'builds', cfgname, 'obj'))
    plib = path.join(cfg['root'], 'builds', cfgname, 'lib')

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
        cases, lang, ncsize = process_cas(cas_names,
                                          mod_files[code_name]['dico'],
                                          mod_files[code_name]['frgb'])
    except Exception as excpt:
        raise Exception([filter_message({'name':'run_cas'},
                                        excpt, options.bypass)])
    cas_files = {}
    # ~~ Find a common root to all CAS files ~~~~~~~~~~~~~~~~~~~~~
    # /!\ in case of multiple CAS files, all CAS files have to leave
    # at the same address
    casdir = ''
    for cas, cas_name in zip(cases, cas_names):
        name = path.basename(cas_name)
        if casdir == '':
            casdir = path.dirname(path.realpath(cas_name))
        elif casdir != path.dirname(path.realpath(cas_name)):
            raise Exception([\
                {'name':'run_cas',
                 'msg':'Location of more than one CAS file '\
                       'is not common to all:'\
                       '     +> you should have all your CAS '\
                       'files within the same directory'}])
        cas_files.update({name:{'code':code_name, 'cas':cas, 'dir':casdir}})
    ncruns = len(cas_files)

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
    #        in cas_files[name]['sortie']
    #     > wdir same as above but would be reset with -w option
    #     > cas_files[name]['wir'] is where the local executable will be
    #     > cas_files[name]['wrt'] is whether to force the update or not
    #     > cas_files[name]['dir'] is where the CAS file is from
    print('\n... handling temporary directories')
    for name in cas_files:
        # ~~> default temporary directory name
        # /!\ includes date/time in the name
        tmp_dir = process_tmp(cas_files[name]['dir']+sep+name)
        wdir = tmp_dir
        cas_files[name].update({'wir':wdir, 'wrt':False, 'sortie':tmp_dir})
        # ~~> user defined directory name
        if options.w_dir != '':
            if ncruns == 1:
                wdir = path.join(cas_files[name]['dir'], options.w_dir)
            else:
                wdir = path.join(cas_files[name]['dir'],
                                 path.basename(options.w_dir)+'_'+name)
            cas_files[name]['wir'] = wdir
        # ~~> dealing with the temporary directory
        if not path.exists(wdir):
            mkdir(wdir)
            cas_files[name]['wrt'] = True

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Read the included CAS File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to include coupling code files in LIT
    #     - if options.run, to run in coupled mode ?? may not need to
    #       know that ??
    #     - if options.compileonly, to aggregate FORTRAN FILEs
    #     - if options.merge, to include coupling code files in ECR
    print('\n... checking coupling between codes')
    for name in cas_files:
        cplages, defaut = get_key_word('COUPLING WITH', cas_files[name]['cas'],\
                                  mod_files[cas_files[name]['code']]['dico'],\
                                  mod_files[cas_files[name]['code']]['frgb'])
        cas_files[name].update({'with':{}})

        #/!\ having done the loop this way it will not check for DELWAQ
        for cplage in cplages:
            for mod in cfg['MODULES']:
                if mod in cplage.lower():

                    # ~~~~ Extract the CAS File name ~~~~~~~~~~~~~~~~~~~~~~~
                    cas_name_plage, defaut = get_key_word(\
                              mod.upper()+' STEERING FILE',
                              cas_files[name]['cas'],
                              mod_files[cas_files[name]['code']]['dico'],
                              mod_files[cas_files[name]['code']]['frgb'])
                    if cas_name_plage == []:
                        cas_name_plage = defaut[0]
                    else:
                        cas_name_plage = cas_name_plage[0].strip("'\"")
                    cas_name_plage = path.join(cas_files[name]['dir'],
                                               cas_name_plage)
                    if not path.isfile(cas_name_plage):
                        raise Exception([\
                            {'name':'run_cas',
                             'msg':'missing coupling CAS file for '+mod+': '+\
                                   cas_name_plage}])

                    # ~~~~ Read the DICO File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                    if mod not in mod_files:
                        dico_file_plage = path.join(cfg['MODULES'][mod]['path'],
                                                    mod+'.dico')
                        if not path.exists(dico_file_plage):
                            raise Exception([\
                                 {'name':'get_dico',
                                  'msg':'could not find the DICO file: '+\
                                        dico_file_plage}])
                        frgb_plage, dico_plage = scan_dico(dico_file_plage)
                        in_files_plage, out_files_plage = \
                                get_io_files_submit(frgb_plage, dico_plage)
                        mod_files.update({mod:{'frgb':frgb_plage,
                                               'in_files':in_files_plage,
                                               'out_files':out_files_plage,
                                               'dico':dico_plage}})

                    # ~~ Read the coupled CAS File ~~~~~~~~~~~~~~~~~~~~~~~~~
                    cas_plage, _, _ = process_cas([cas_name_plage],
                                                  mod_files[mod]['dico'],
                                                  mod_files[mod]['frgb'])
                    cas_files[name]['with'].update({
                        cas_name_plage:{'code':mod,
                                        'cas':cas_plage[0]}})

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
    nctile, ncnode, ncsize = check_para_tilling(options.nctile, options.ncnode,
                                                options.ncsize, ncruns, ncsize)
    if cfg['MPI'] != {}:
        ncsize = max(1, ncsize)
    elif ncsize > 1:
        raise Exception([\
              {'name':'run_cas',
               'msg':'parallel inconsistency: ' \
               '\n     +> you may be using an inappropriate configuration: '\
               +cfgname+ \
               '\n     +> or may be wishing for scalar mode while setting to '\
               +str(ncsize)+' processors'}])
    if cfg['MPI'] == {}:
        ncsize = 0
    # ~~ Forces keyword if parallel ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # /!\ in case of multiple CAS files, you have to have the same ncsize
    if lang == 1:
        proc_parall = 'PROCESSEURS PARALLELES'
    elif lang == 2:
        proc_parall = 'PARALLEL PROCESSORS'
    # Adding the number of processors in the cas file
    for name in cas_files:
        cas_files[name]['cas'] = \
            set_key_value(proc_parall, cas_files[name]['cas'],
                          mod_files[cas_files[name]['code']]['frgb'], ncsize)
        # Adding in coupled cas file as well
        for modcasname in cas_files[name]['with']:
            tmp = mod_files[cas_files[name]['with'][modcasname]['code']]['frgb']
            set_key_value(proc_parall,
                          cas_files[name]['with'][modcasname]['cas'],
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
        for name in cas_files:
            cas_file = cas_files[name]
            # >>> Placing yourself where the CAS File is
            chdir(cas_file['dir'])
            # >>> Copy INPUT files into wdir
            try:
                section_name, zone_name, weir_name = process_lit(\
                    cas_file['cas'],
                    mod_files[cas_file['code']]['in_files'],
                    cas_file['wir'], ncsize, cas_file['wrt'],
                    mod_files[cas_file['code']]['dico'],
                    mod_files[cas_file['code']]['frgb'],
                    options.use_link)
                # Adding section name to CAS file information as the coupled
                # module might have sections and zones as well
                cas_file['section'] = section_name
                cas_file['zone'] = zone_name
                cas_file['weir'] = weir_name
            except Exception as excpt:
                raise Exception([filter_message({'name':'run_cas'},
                                                excpt, options.bypass)])
            for cplage in cas_file['with']:
                try:
                    section_name, zone_name, weir_name = process_lit(\
                        cas_file['with'][cplage]['cas'],
                        mod_files[cas_file['with'][cplage]['code']]['in_files'],
                        cas_file['wir'], ncsize, cas_file['wrt'],
                        mod_files[cas_file['code']]['dico'],
                        mod_files[cas_file['code']]['frgb'],
                        options.use_link)
                    cas_file['with'][cplage]['section'] = section_name
                    cas_file['with'][cplage]['zone'] = zone_name
                    cas_file['with'][cplage]['weir'] = weir_name
                except Exception as excpt:
                    raise Exception([filter_message({'name':'run_cas'},
                                                    excpt, options.bypass)])
            # >>> Placing yourself into the wdir
            chdir(cas_file['wir'])
            # >>> Creating LNG file
            process_config(lang)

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
        for name in cas_files:
            cas_file = cas_files[name]
            # >>> Placing yourself where the CAS is
            chdir(cas_file['dir'])
            try:
                cas_file['exe'], _ = process_executable(\
                    cas_file, pbin, plib, pobj, cfg['SYSTEM'],
                    mod_files[cas_file['code']]['dico'],
                    mod_files[cas_file['code']]['frgb'],
                    cfg['TRACE'], options.bypass)
            except Exception as excpt:
                raise Exception([filter_message(\
                      {'name':'run_cas',
                       'msg':'failed to compile'}, excpt, options.bypass)])
            cas_file['run'] = cas_file['exe']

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
            mpicmd = get_mpi_cmd(cfg['MPI']).replace('<root>', cfg['root'])
            # mpi_exec supports: -n <ncsize> -wdir <wdir> <exename>
            mpicmd = mpicmd.replace('<ncsize>', str(ncsize))
            for name in cas_files:
                cas_file = cas_files[name]
                # >>> Parallel execution configuration
                chdir(cas_file['wir'])
                mpi = mpicmd
                # ~~> filling in the blanks
                mpi = mpi.replace('<wdir>', cas_file['wir'])
                cas_file['mpi'] = mpi
                if not options.split:
                    cas_file['run'] = mpi.replace('<exename>',
                                                  cas_file['exe'])
                # ~~> no file handling necessary if hpcpass
                if hpcpass:
                    continue
                # ~~> Creating the HOST file
                put_file_content(hostfile, hosts)
                # ~~> Creating the PARA file
                put_file_content('PARAL',
                                 [str(ncsize),
                                  str(len(cas_file['wir']+sep)),
                                  cas_file['wir']+sep, ''])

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
            for name in cas_files:
                cas_file = cas_files[name]
                work_dir = cas_file['wir']\
                           .replace(cas_file['dir'], '.')
                print('         -> in <'+work_dir+sep+'>'\
                      + ' run with EXE:'\
                      '\n                      '\
                      + path.basename(cas_file['exe']))
        else:
            print('     +> or run with MPI: ')
            for name in cas_files:
                cas_file = cas_files[name]
                print('                      '+cas_file['run'])
        return []

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the PARTEL command and partitioning ~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.split, to execute PARTEL if ncsize > 0
    #     - options.compileonly is out already
    if not options.merge and not options.run and ncsize > 0 and not hpcpass:
        print('\n... modifying run command to PARTEL instruction')
        for name in cas_files:
            cas_file = cas_files[name]
            chdir(cas_file['wir'])
            # ~~> Path
            parcmd = get_partel_cmd(pbin, cfg,
                                    cas_file).replace('<root>', cfg['root'])
            # >>> Add running command
            cas_file.update({'par':parcmd})

            # ~~> Run PARTEL for the base files
            # (GEO,g_conlim,SECTIONS,ZONES,WEIRS)
            # Global g_conlim file
            g_conlim = get_conlim(cas_file['cas'],
                                  mod_files[cas_file['code']]['in_files'])
            # Global GEO file
            g_geo, g_fmt_geo, g_bnd = get_glogeo(\
                      cas_file['cas'],
                      mod_files[cas_file['code']]['in_files'])
            section_name = cas_file['section']
            zone_name = cas_file['zone']
            weir_name = cas_file['weir']
            # Identify the partitioner to use for Partel
            part2int = {"'METIS'":1, "'SCOTCH'":2, "'PARMETIS'":3,
                        "'PTSCOTCH'":4}
            idx = -1
            if "PARTITIONING TOOL" in cas_file['cas'][1][0]:
                idx = cas_file['cas'][1][0].index("PARTITIONING TOOL")
            if "PARTITIONNEUR" in cas_file['cas'][1][0]:
                idx = cas_file['cas'][1][0].index("PARTITIONNEUR")
            # If the key in not in the steering file we use metis
            partitionner = cas_file['cas'][1][1][idx][0]
            i_part = 1 if idx == -1 else part2int[partitionner]
            try:
                run_partition(parcmd, g_geo, g_fmt_geo, g_conlim, ncsize,
                              options.bypass, section_name, zone_name,
                              weir_name, i_part)
            except Exception as excpt:
                raise Exception([filter_message(\
                      {'name':'run_cas',
                       'msg':'Could not partition the base files for the '\
                             'following CAS file: '+name},
                      excpt, options.bypass)])
            # ~~> Copy partition for the other input files
            copy_partition(parcmd, cas_file['cas'], g_geo, g_fmt_geo, g_conlim,
                           mod_files[cas_file['code']]['in_files'],
                           ncsize, False, section_name, zone_name, weir_name,
                           options.use_link, i_part)

            for cplage in cas_file['with']:
                cas_cpl = cas_file['with'][cplage]
                g_conlim = get_conlim(cas_cpl['cas'],
                                      mod_files[cas_cpl['code']]['in_files'])
                g_geo, g_fmt_geo, g_bnd = get_glogeo(\
                        cas_cpl['cas'],
                        mod_files[cas_cpl['code']]['in_files'])
                section_name = cas_cpl['section']
                zone_name = cas_cpl['zone']
                weir_name = cas_cpl['weir']
                try:
                    run_partition(parcmd, g_geo, g_fmt_geo, g_conlim, ncsize,
                                  options.bypass, section_name, zone_name,
                                  weir_name, i_part)
                except Exception as excpt:
                    raise Exception([filter_message(\
                          {'name':'run_cas',
                           'msg':'Could not partition the base files for the '\
                                 'CAS file couled with: '+name},
                          excpt, options.bypass)])
                # ~~> Copy partition for the other input files
                copy_partition(parcmd, cas_cpl['cas'], g_geo, g_fmt_geo,
                               g_conlim, mod_files[cas_cpl['code']]['in_files'],
                               ncsize, False, section_name, zone_name,
                               weir_name, options.use_link, i_part)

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
    #     > cas_files.values()[0]['sortie']
    print('\n... handling sortie file(s)')
    if not options.sortie_file:
        for name in cas_files:
            cas_files[name]['sortie'] = None
    else:
        if options.merge:
            # try re-using existing/latest sortie file with same root name
            for name in cas_files:
                output_dir = path.join(cas_files[name]['wir'],
                                       path.basename(name))
                sortie_file = get_latest_output_files(output_dir)[0]
                cas_files[name]['sortie'] = path.basename(sortie_file)
        else:
            # define the filename (basename) of the sortie file
            for name in cas_files:
                cas_files[name]['sortie'] = \
                          path.basename(cas_files[name]['sortie'])+'.sortie'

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
    #     - cas_files[name]['run'] and cas_files[name]['sortie'] otherwise
        if cfg['HPC'] == {}:
            # /!\ This should be done in parallel when multiple cas_files
            for name in cas_files:
                chdir(cas_files[name]['wir'])
                print('\n\n'+cas_files[name]['run']+'\n\n')
                # ~~> added banner - TODO: add RELEASE to the dico
                #mod_file = mod_files[cas_files[name]['code']]
                #value, defaut = get_key_word('RELEASE', cas_files[name]['cas'],
                #                           mod_file['dico'], mod_file['frgb'])
                #if defaut != []:
                #    print('\n'.join(banner(cas_files[name]['code']+\
                #            ' - '+defaut[0].lower())))
                # ~~> here you go run
                if not run_code(cas_files[name]['run'],
                                cas_files[name]['sortie']):
                    raise Exception([filter_message(\
                         {'name':'run_cas',
                          'msg':'Did not seem to catch that error...'})])

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling the HPC before running ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # You need to do this if ...
    #     - if options.run, obvisouly this is the main executable to run
    # Inputs ...
    #     - ncsize, nctilem ncnode, wdir, casdir, options, code_name
    #     - cfg['HPC']['STDIN'] and cfg['MPI']['HOSTS']
    #     - cas_files.values()[0]['sortie'] and cas_files.values()[0]['exe']
    #     - cas_files[name]['run']
    # Outputs ...
    #     > runcmd and put_file_content(stdinfile,)
        elif 'STDIN' not in cfg['HPC']:
            raise Exception([\
                  {'name':'run_cas',
                   'msg':'\nI would need the key hpc_stdin in you '\
                         'configuration so I can launch your simulation '\
                         'on the HPC queue.'}])
        else:
            job_id = ''
            # /!\ This is being done in parallel when multiple cas_files
            for name in cas_files:
                #if not hpcpass:
                chdir(cas_files[name]['wir'])
                print('\n... modifying run command to HPC instruction')
                # ~~> HPC Command line launching runcode
                hpccmd = get_hpc_cmd(cfg['HPC']).replace('<root>',
                                                         cfg['root'])
                if not hpcpass:
                    hpccmd = hpccmd.replace('<wdir>', cas_files[name]['wir'])
                else:
                    hpccmd = hpccmd.replace('<wdir>', cas_files[name]['dir'])
                # ~~> HPC dependency between jobs
                hpcjob = get_hpc_depend(cfg['HPC'])
                if hpcjob != '' and job_id != '' and hpcpass:
                    hpccmd = hpccmd + ' ' + hpcjob.replace('<jobid>', job_id)
                # ~~> HPC queueing script
                stdinfile = cfg['HPC']['STDIN'][0]    # only one key for now
                stdin = cfg['HPC']['STDIN'][1]
                if cfg['MPI'] != {}:
                    stdin = stdin.replace('<hosts>', cfg['MPI']['HOSTS'])
                stdin = stdin.replace('<root>', cfg['root'])
                stdin = stdin.replace('<configName>', cfgname)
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
                stdin = stdin.replace('<codename>', code_name)
                stdin = stdin.replace('\n ', '\n')
                if not hpcpass:
                    # /!\ HPC_STDIN in the TMP directory
                    stdin = stdin.replace('<wdir>', cas_files[name]['wir'])
                else:
                    stdin = stdin.replace('<wdir>', cas_files[name]['dir'])
                sortie = 'hpc-job.sortie'
                if options.sortie_file:
                    sortie = cas_files[name]['sortie']
                stdin = stdin.replace('<sortiefile>', sortie)
                # ~~> Recreate the <mpi_exec> (option --hpc)
                if not hpcpass:
                    if 'exe' in cas_files[name]:
                        stdin = stdin.replace('<exename>',\
                                    path.basename(cas_files[name]['exe']))
                    else:
                        stdin = stdin.replace('<exename>',
                                              cas_files[name]['run'])
                    # /!\ serial mode
                    stdin = stdin.replace('<mpi_cmdexec>',
                                          cas_files[name]['run'])
                # ~~> Recreate the runcode.py command
                else:
                    stdin = stdin.replace('<exename>', name)
                    runcmd = 'runcode.py ' + code_name + ' --mpi '
                    if options.config_name != '':
                        runcmd = runcmd + ' -c ' + options.config_name
                    if options.config_file != '':
                        runcmd = runcmd + ' -f ' + options.config_file
                    if options.root_dir != '':
                        runcmd = runcmd + ' -r ' + options.root_dir
                    runcmd = runcmd + ' -s '
                    if options.tmpdirectory:
                        runcmd = runcmd + ' -t '
                    runcmd = runcmd + ' -w ' + cas_files[name]['wir']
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
                chdir(cas_files[name]['wir'])
                put_file_content(stdinfile, stdin.split('\n'))

                # ~~> added banner
                mod_file = mod_files[cas_files[name]['code']]
                _, defaut = get_key_word('RELEASE', cas_files[name]['cas'],
                                         mod_file['dico'], mod_file['frgb'])
                print('\n'.join(banner(cas_files[name]['code']+' - '+\
                      defaut[0].lower())))
                # ~~> here you go run
                if not run_code(hpccmd, sortie):
                    raise Exception([filter_message(\
                          {'name':'run_cas',
                           'msg':'Did not seem to catch that error...'})])
                job_id = get_file_content(sortie)[0].strip()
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
        execmd = get_gretel_cmd(pbin, cfg).replace('<root>', cfg['root'])
        # ~~> Run GRETEL
        for name in cas_files:
            print('     +> '+name)
            chdir(cas_files[name]['wir'])
            # Global GEO file
            cas = cas_files[name]
            g_geo, g_fmt_geo, g_bnd = get_glogeo(cas['cas'],\
                                  mod_files[cas['code']]['in_files'])
            run_recollection(execmd, cas['cas'], g_geo, g_fmt_geo, g_bnd,
                             mod_files[cas['code']]['out_files'],
                             ncsize, options.bypass)
            for cplage in cas_files[name]['with']:
                cas_cpl = cas_files[name]['with'][cplage]
                g_geo, g_fmt_geo, g_bnd = get_glogeo(cas_cpl['cas'],\
                                    mod_files[cas_cpl['code']]['in_files'])
                run_recollection(execmd, cas_cpl['cas'], g_geo, g_fmt_geo,
                                 g_bnd, mod_files[cas_cpl['code']]['out_files'],
                                 ncsize, options.bypass)

    # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    # ~~ Handling all output files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\n'+'~'*72+'\n')
    print('... handling result files\n')
    sortiefiles = []
    for name in cas_files:
        print('     +> '+name)
        chdir(cas_files[name]['wir'])
        # ~~> copying all primary result files
        cas = cas_files[name]
        files = process_ecr(cas['cas'], mod_files[cas['code']]['out_files'],
                            cas['dir'],
                            cas['sortie'], ncsize)
        if options.sortie_file:
            sortiefiles.extend(files)
        # ~~> copying all coupled result files
        for cplage in cas['with']:
            cas_cpl = cas_files[name]['with'][cplage]
            files = process_ecr(cas_cpl['cas'],
                                mod_files[cas_cpl['code']]['out_files'],
                                cas['dir'], None,
                                ncsize)
            if options.sortie_file:
                sortiefiles.extend(files)
        # ~~> zipping sortie files if necessary
        if not options.nozip and ncsize > 1 and options.sortie_file:
            zipsortie(sortiefiles[0])
        # ~~> post-processing the ARTEMIS animation file if necessary
        files = process_artnim(cas['cas'], cas['dir'],
                               mod_files[cas['code']]['dico'],
                               mod_files[cas['code']]['frgb'])

    # ~~ Handling Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if options.tmpdirectory:
        chdir(casdir)
        for name in cas_files:
            try:
                remove_directories(cas_files[name]['wir'])
            except Exception as excpt:
                print('\n\nWarning: Your operating system does not '\
                        'allow me to remove a directory\n\n')

    return sortiefiles

