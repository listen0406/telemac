"""
File containing the Study class that is used to run a steering file
"""
from config import CFGS
from os import path, mkdir, sep, chdir
from time import localtime, strftime

from execution.parser_keywords import scan_dico, get_io_files_submit, \
                                      get_key_word, set_key_value
from execution.process import process_cas, process_lit, process_config, \
                              process_executable, check_para_tilling, \
                              process_ecr, process_artnim
from execution.get import get_mpi_cmd, get_glogeo, get_conlim, get_partel_cmd, \
                          get_hpc_cmd, get_hpc_depend, get_gretel_cmd, \
                          get_partitionner
from execution.run import run_partition, run_code, run_recollection
from utils.files import put_file_content, get_file_content, zipsortie, \
                        remove_directories
from postel.parser_output import get_latest_output_files


class Study(object):
    """
    Define a study it can them be split, compiled, run, merge
    """

    def __init__(self, steering_file, code_name, working_dir):
        """
        Init function

        @param steering_file (string) Name of the steering file to run
        @param code_name (string) Name of the module used
        @param working_dir_name (string) If not empty will be the name of the
                                         working directory
        """
        if not path.exists(steering_file):
            raise Exception(\
                 "Could not find your steering file {}".format(steering_file))
        self.steering_file = steering_file
        self.code_name = code_name

        # Getting configuration information
        self.cfgname = CFGS.cfgname
        self.cfg = CFGS.configs[CFGS.cfgname]

        # Searching for the dictionary associated with the steering case
        dico_file = path.join(self.cfg['MODULES'][self.code_name]['path'],
                              self.code_name+'.dico')
        if not path.exists(dico_file):
            raise Exception(\
                'could not find the dictionary file: {}'.format(dico_file))

        frgb, dico = scan_dico(dico_file)
        input_files, out_files = get_io_files_submit(frgb, dico)

        # ~~> mod_files avoids duplication of dico parsing
        self.mod_files = {code_name:{'frgb':frgb,
                                     'in_files':input_files,
                                     'out_files':out_files,
                                     'dico':dico}}

        # ~~> processing steegin file
        cas, self.lang, self.ncsize = process_cas(\
                self.steering_file,
                self.mod_files[code_name]['dico'],
                self.mod_files[code_name]['frgb'])

        casdir = path.dirname(path.realpath(self.steering_file))
        self.cas = {'code':code_name, 'cas':cas, 'dir':casdir}

        # parsing informations for coupled modules steering files
        cplages, defaut = get_key_word(\
                'COUPLING WITH',
                self.cas['cas'],\
                self.mod_files[self.cas['code']]['dico'],\
                self.mod_files[self.cas['code']]['frgb'])

        self.ncnode = 1
        self.nctile = 1

        self.cas['with'] = {}

        #/!\ having done the loop this way it will not check for DELWAQ
        cpl_codes = []
        for cplage in cplages:
            for mod in self.cfg['MODULES']:
                if mod in cplage.lower():
                    cpl_codes.append(mod)

        for code in cpl_codes:
            # ~~~~ Extract the CAS File name ~~~~~~~~~~~~~~~~~~~~~~~
            cas_name_cpl, defaut = get_key_word(\
                      code.upper()+' STEERING FILE',
                      self.cas['cas'],
                      self.mod_files[self.cas['code']]['dico'],
                      self.mod_files[self.cas['code']]['frgb'])
            # TODO: is that really possible ? not setting cas_name_cpl
            if cas_name_cpl == []:
                cas_name_cpl = defaut[0]
            else:
                cas_name_cpl = cas_name_cpl[0].strip("'\"")
            cas_name_cpl = path.join(self.cas['dir'],
                                     cas_name_cpl)

            if not path.isfile(cas_name_cpl):
                raise Exception([\
                    {'name':'run_cas',
                     'msg':'missing coupling CAS file for '+code+': '+\
                           cas_name_cpl}])

            # ~~~~ Read the DICO File ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if code not in self.mod_files:
                dico_file_plage = path.join(self.cfg['MODULES'][code]['path'],
                                            code+'.dico')
                if not path.exists(dico_file_plage):
                    raise Exception([\
                         {'name':'get_dico',
                          'msg':'could not find the DICO file: '+\
                                dico_file_plage}])
                frgb_plage, dico_plage = scan_dico(dico_file_plage)
                in_files_plage, out_files_plage = \
                        get_io_files_submit(frgb_plage, dico_plage)

                self.mod_files.update(\
                        {code:{'frgb':frgb_plage,
                               'in_files':in_files_plage,
                               'out_files':out_files_plage,
                               'dico':dico_plage}})

            # ~~ Read the coupled CAS File ~~~~~~~~~~~~~~~~~~~~~~~~~
            cas_plage, _, _ = process_cas(\
                    cas_name_cpl,
                    self.mod_files[code]['dico'],
                    self.mod_files[code]['frgb'])

            self.cas['with'].update({
                cas_name_cpl:{'code':code,
                              'cas':cas_plage}})

        # ~~> structural assumptions
        self.pbin = path.join(self.cfg['root'], 'builds', self.cfgname, 'bin')
        self.pobj = self.cfg['MODULES'][self.code_name]['path'].replace(\
               path.join(self.cfg['root'], 'sources'),
               path.join(self.cfg['root'], 'builds', self.cfgname, 'obj'))
        self.plib = path.join(self.cfg['root'], 'builds', self.cfgname, 'lib')

        self.set_working_dir(working_dir)
        self.set_exe()


    def set_working_dir(self, working_dir_name=''):
        """
        Set the working directory for the study by default:
        steering_cas_YYYY-MM-HHh-MMm-SSs/

        @param working_dir_name (string) If not empty will be the name of the
                                         working directory
        """
        # ~~> default temporary directory name
        # /!\ includes date/time in the name
        tmp_dir = self.cas['dir']+sep+\
                  path.basename(self.steering_file) + '_' + \
                  strftime("%Y-%m-%d-%Hh%Mmin%Ss", localtime())
        wdir = tmp_dir
        self.cas['wir'] = wdir
        self.cas['wrt'] = False
        self.cas['sortie'] = tmp_dir
        # ~~> user defined directory name
        if working_dir_name != '':
            wdir = path.join(self.cas['dir'], working_dir_name)
            self.cas['wir'] = wdir

    def create_working_dir(self):
        """
        Creates the working_dir for the study
        """
        wdir = self.cas['wir']
        # ~~> dealing with the temporary directory
        if not path.exists(wdir):
            mkdir(wdir)
            self.cas['wrt'] = True

    def set_ncsize(self, ncsize, ncnode, nctile):
        """
        Overwrite the nimber of parallel processor in the steering file

        @param ncsize (int) The total number of cores
        @param nctile (int): number of cores per node given by user
        @param ncnode (int): number of nodes given by user
        """
        self.nctile, self.ncnode, ncsize = \
                check_para_tilling(nctile, ncnode,
                                   ncsize, 1, self.ncsize)
        if self.cfg['MPI'] != {}:
            ncsize = max(1, ncsize)
        elif ncsize > 1:
            raise Exception([\
             {'name':'run_cas',
              'msg':'parallel inconsistency: ' \
                '\n     +> you may be using an inappropriate configuration: '\
                +self.cfgname+ \
                '\n     +> or may be wishing for scalar mode while setting to '\
                +str(ncsize)+' processors'}])
        if self.cfg['MPI'] == {}:
            ncsize = 0
        # ~~ Forces keyword if parallel ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # /!\ in case of multiple CAS files, you have to have the same ncsize
        parall_key = \
          'PROCESSEURS PARALLELES' if self.lang == 1 else 'PARALLEL PROCESSORS'
        self.cas['cas'] = \
            set_key_value(parall_key, self.cas['cas'],
                          self.mod_files[self.cas['code']]['frgb'],
                          ncsize)
        # Adding in coupled cas file as well
        for code in self.cas['with']:
            tmp = self.mod_files[self.cas['with'][code]['code']]['frgb']
            set_key_value(parall_key,
                          self.cas['with'][code]['cas'],
                          tmp, ncsize)
        self.ncsize = ncsize

    def fill_working_dir(self, use_link=False):
        """
        Filling temporary folder copying files

        @param use_link (boolean) If True making link instead of copy
        """
        # >>> Placing yourself where the CAS File is
        chdir(self.cas['dir'])
        # >>> Copy INPUT files into wdir
        # TODO: Handle section, weirs, zones differently via get ?
        # Would allow to remove dico and frgb arguments of process_lit
        section_name, zone_name, weir_name = process_lit(\
            self.cas['cas'],
            self.mod_files[self.cas['code']]['in_files'],
            self.cas['wir'],
            self.ncsize,
            self.cas['wrt'],
            self.mod_files[self.cas['code']]['dico'],
            self.mod_files[self.cas['code']]['frgb'],
            use_link)
        # Adding section name to CAS file information as the coupled
        # module might have sections and zones as well
        self.cas['section'] = section_name
        self.cas['zone'] = zone_name
        self.cas['weir'] = weir_name

        for cplage in self.cas['with']:
            cas_cpl = self.cas['with'][cplage]
            section_name, zone_name, weir_name = process_lit(\
                cas_cpl['cas'],
                self.mod_files[cas_cpl['code']]['in_files'],
                self.cas['wir'],
                self.ncsize,
                self.cas['wrt'],
                self.mod_files[cas_cpl['code']]['dico'],
                self.mod_files[cas_cpl['code']]['frgb'],
                use_link)
            self.cas['with'][cplage]['section'] = section_name
            self.cas['with'][cplage]['zone'] = zone_name
            self.cas['with'][cplage]['weir'] = weir_name
        # >>> Placing yourself into the wdir
        chdir(self.cas['wir'])
        # >>> Creating LNG file
        process_config(self.lang)


    def build_mpi_cmd(self, hosts):
        """
        Set the mpi command string

        @param hosts (string) Name of the host on which to run the mpi command
        """
        # ~~> MPI host file provided through the command line
        if hosts != '':
            if 'HOSTS' in self.cfg['MPI']:
                self.cfg['MPI']['HOSTS'] = hosts.replace(':', ' ')
            else:
                self.cfg['MPI'].update({'HOSTS':hosts.replace(':', ' ')})
        # ~~> MPI Command line and options ( except <exename> )
        # /!\ cfg['MPI'] is also modified
        mpicmd = get_mpi_cmd(self.cfg['MPI'])\
                  .replace('<root>', self.cfg['root'])
        # mpi_exec supports: -n <ncsize> -wdir <wdir> <exename>
        mpicmd = mpicmd.replace('<ncsize>', str(self.ncsize))
        # >>> Parallel execution configuration
        mpi = mpicmd
        # ~~> filling in the blanks
        mpi = mpi.replace('<wdir>', self.cas['wir'])
        self.cas['mpi'] = mpi

    def set_exe(self):
        """
        Set the name of the executable of the study
        """
        dico = self.mod_files[self.cas['code']]['dico']
        frgb = self.mod_files[self.cas['code']]['frgb']
        value, _ = get_key_word('FORTRAN FILE', self.cas['cas'], dico, frgb)

        ext = self.cfg['SYSTEM']['sfx_exe']
        # If we have a user_fortran
        if value != []:
            user_fortran = value[0].strip("'\"")
            use_file = 'out_'+path.basename(path.splitext(user_fortran)[0])+ext

            exe_name = path.join(self.cas['wir'], use_file)
        else:
            exe_file = path.join(self.pbin, self.code_name+ext)
            use_file = 'out_' + path.basename(exe_file)
            exe_name = path.join(self.cas['wir'], use_file)

        self.cas['exe'] = exe_name
        self.cas['run'] = self.cas['exe']

    def compile_exe(self, bypass):
        """
        Compile the executable

        @param hpcpass (boolean) If True not creating the PARAL and CONFIG
                                 files
        @param split (boolean) If True only doing split part
        @param bypass (boolean) If True bypassing errors
        """
        # >>> Placing yourself where the CAS is
        chdir(self.cas['dir'])

        self.cas['exe'], _ = process_executable(\
            self.cas, self.pbin, self.plib, self.pobj, self.cfg['SYSTEM'],
            self.mod_files[self.cas['code']]['dico'],
            self.mod_files[self.cas['code']]['frgb'],
            self.cfg['TRACE'], bypass)

    def generate_mpi_files(self):
        """
        Generate the PARAL and HOSTFILE files need by telemac-mascaret
        """

        if self.cfg['MPI'] != {}:
            # ~~> MPI host file ( may be re-written by the HPC INFILE script )
            hostfile = self.cfg['MPI']['HOSTFILE']
            hosts = []
            n = 0
            while n < self.ncsize:
                for i in self.cfg['MPI']['HOSTS'].split():
                    hosts.append(i)
                    n += 1
                    if n == self.ncsize:
                        break
            chdir(self.cas['wir'])
            # ~~> Creating the HOST file
            put_file_content(hostfile, hosts)
            # ~~> Creating the PARA file
            put_file_content('PARAL',
                             [str(self.ncsize),
                              str(len(self.cas['wir']+sep)),
                              self.cas['wir']+sep, ''])

    def partionning(self, use_link):
        """
        Running partionning of the input files
        """
        chdir(self.cas['wir'])
        # ~~> Path
        pbin = path.join(self.cfg['root'], 'builds', self.cfgname, 'bin')
        parcmd = get_partel_cmd(pbin, self.cfg,
                                self.cas).replace('<root>', self.cfg['root'])
        # >>> Add running command
        self.cas.update({'par':parcmd})

        # ~~> Run PARTEL for the base files
        # (GEO,g_conlim,SECTIONS,ZONES,WEIRS)
        in_files = self.mod_files[self.cas['code']]['in_files']
        # Global g_conlim file
        g_conlim = get_conlim(self.cas['cas'],
                              in_files)
        # Global GEO file
        g_geo, g_fmt_geo, _ = get_glogeo(\
                  self.cas['cas'],
                  in_files)
        section_name = self.cas['section']
        zone_name = self.cas['zone']
        weir_name = self.cas['weir']
        # Identify the partitioner to use for Partel
        dico = self.mod_files[self.cas['code']]['dico']
        frgb = self.mod_files[self.cas['code']]['frgb']
        i_part = get_partitionner(self.cas['cas'],
                                  dico, frgb)
        #Are we gonna concatenate the output of partel or not ?
        concat, concat_default = get_key_word('CONCATENATE PARTEL OUTPUT',
                                              self.cas['cas'], dico, frgb)
        if concat == []:
            if concat_default != []:
                concat = concat_default[0]
            else:
                concat = 'NO'
        else:
            if concat[0] == 'TRUE':
                concat = 'YES'
            else:
                concat = 'NO'

        # ~~> Run partitioning/duplication for all input files
        run_partition(parcmd, self.cas['cas'], g_geo, g_fmt_geo, g_conlim,
                      in_files,
                      self.ncsize, False, section_name, zone_name, weir_name,
                      use_link, i_part, concat)

        # Same actions for coupled steering files
        for cplage in self.cas['with']:
            cas_cpl = self.cas['with'][cplage]
            in_files = self.mod_files[cas_cpl['code']]['in_files']
            g_conlim = get_conlim(\
                    cas_cpl['cas'],
                    in_files)
            g_geo, g_fmt_geo, _ = get_glogeo(\
                    cas_cpl['cas'],
                    in_files)
            section_name = cas_cpl['section']
            zone_name = cas_cpl['zone']
            weir_name = cas_cpl['weir']
            run_partition(parcmd, cas_cpl['cas'], g_geo, g_fmt_geo,
                          g_conlim,
                          in_files,
                          self.ncsize, False, section_name, zone_name,
                          weir_name, use_link, i_part, concat)

    def set_sortie(self, sortie_file, merge):
        """
        Defining name of 'sortie' files
        """
        if not sortie_file:
            self.cas['sortie'] = None
        else:
            if merge:
                # try re-using existing/latest sortie file with same root name
                output_dir = path.join(self.cas['wir'],
                                       path.basename(self.steering_file))
                sortie_file = get_latest_output_files(output_dir)[0]
                self.cas['sortie'] = path.basename(sortie_file)
            else:
                # define the filename (basename) of the sortie file
                self.cas['sortie'] = path.basename(self.cas['sortie'])+'.sortie'

    def run_local(self):
        """
        Local run of the study (sequential or parallel)
        """
        chdir(self.cas['wir'])
        print('\n\n'+self.cas['run']+'\n\n')
        # ~~> here you go run
        if not run_code(self.cas['run'],
                        self.cas['sortie']):
            raise Exception([\
                 {'name':'run_cas',
                  'msg':'Did not seem to catch that error...'}])

    def run_hpc_exe(self, options, job_id=''):
        """
        Run only the execution of telemac-mascaret executable in job scheduler

        @return job_id (integer) Id of the job that was launched
        """
        # /!\ This is being done in parallel when multiple cas_files
        #if not hpcpass:
        chdir(self.cas['wir'])
        # ~~> HPC Command line launching runcode
        hpccmd = get_hpc_cmd(self.cfg['HPC']).replace('<root>',
                                                      self.cfg['root'])
        hpccmd = hpccmd.replace('<wdir>', self.cas['wir'])
        # ~~> HPC dependency between jobs
        hpcjob = get_hpc_depend(self.cfg['HPC'])
        if hpcjob != '' and job_id != '':
            hpccmd = hpccmd + ' ' + hpcjob.replace('<jobid>', job_id)
        # ~~> HPC queueing script
        stdin_file = self.cfg['HPC']['STDIN'][0]    # only one key for now
        stdin = self.cfg['HPC']['STDIN'][1]
        stdin, sortie = self.fill_hpc_stdin(stdin, options)
        # working from working dir
        stdin = stdin.replace('<wdir>', self.cas['wir'])
        # ~~> Recreate the <mpi_exec> (option --hpc)
        stdin = stdin.replace('<exename>', self.cas['run'])
        # /!\ serial mode
        stdin = stdin.replace('<mpi_cmdexec>', self.cas['run'])

        # ~~> Write to HPC_STDIN
        chdir(self.cas['wir'])
        put_file_content(stdin_file, stdin.split('\n'))

        # ~~> here you go run
        if not run_code(hpccmd, sortie):
            raise Exception([\
                  {'name':'run_cas',
                   'msg':'Did not seem to catch that error...'}])
        job_id = get_file_content(sortie)[0].strip()
        print('... Your simulation ('+self.steering_file+\
              ') has been launched through the queue.\n')
        print('   +> You need to wait for completion before re-collecting'\
              'files using the option --merge\n')

        return job_id

    def fill_hpc_stdin(self, stdin, options):
        """
        Replacing tags in file with the one given in options

        @param stdin (string) The content of HPC_STDIN
        @param options (Values) Options of the script runcode.py

        @return (stdin, sortie) The update content of HPC_STDIN and sortie
        """
        if self.cfg['MPI'] != {}:
            stdin = stdin.replace('<hosts>', self.cfg['MPI']['HOSTS'])
        stdin = stdin.replace('<root>', self.cfg['root'])
        stdin = stdin.replace('<configName>', self.cfgname)
        stdin = stdin.replace('<ncsize>', str(self.ncsize))
        stdin = stdin.replace('<nctile>', str(self.nctile))
        stdin = stdin.replace('<ncnode>', str(self.ncnode))
        stdin = stdin.replace('<email>', options.email)
        stdin = stdin.replace('<jobname>', options.jobname)
        time = strftime("%Y-%m-%d-%Hh%Mmin%Ss", localtime())
        stdin = stdin.replace('<time>', time)
        stdin = stdin.replace('<queue>', options.hpc_queue)
        stdin = stdin.replace('<walltime>', options.walltime)
        stdin = stdin.replace('<codename>', self.code_name)
        stdin = stdin.replace('\n ', '\n')
        stdin = stdin.replace('<wdir>', self.cas['dir'])

        sortie = 'hpc-job.sortie'
        if options.sortie_file:
            sortie = self.cas['sortie']
        stdin = stdin.replace('<sortiefile>', sortie)

        return stdin, sortie


    def run_hpc_full(self, options, job_id=''):
        """
        Rerun whole script in jpbscheduler

        @return job_id (integer) Id of the job that was launched
        """
        chdir(self.cas['wir'])
        # ~~> HPC Command line launching runcode
        hpccmd = get_hpc_cmd(self.cfg['HPC']).replace('<root>',
                                                      self.cfg['root'])
        hpccmd = hpccmd.replace('<wdir>', self.cas['wir'])

        # ~~> HPC dependency between jobs
        hpcjob = get_hpc_depend(self.cfg['HPC'])
        if hpcjob != '' and job_id != '':
            hpccmd = hpccmd + ' ' + hpcjob.replace('<jobid>', job_id)

        # ~~> HPC queueing script
        stdin_file = self.cfg['HPC']['STDIN'][0]    # only one key for now

        stdin = self.cfg['HPC']['STDIN'][1]
        stdin = stdin.replace('<exename>', self.steering_file)
        # Replacing tags by options values
        stdin, sortie = self.fill_hpc_stdin(stdin, options)

        # Building runcode.py command
        runcmd = 'runcode.py ' + self.code_name + ' --mpi '
        if options.config_name != '':
            runcmd = runcmd + ' -c ' + options.cfgname
        if options.config_file != '':
            runcmd = runcmd + ' -f ' + options.config_file
        if options.root_dir != '':
            runcmd = runcmd + ' -r ' + options.root_dir
        runcmd = runcmd + ' -s '
        if options.tmpdirectory:
            runcmd = runcmd + ' -t '
        runcmd = runcmd + ' -w ' + self.cas['wir']
        runcmd = runcmd + ' --nctile ' + str(self.nctile)
        runcmd = runcmd + ' --ncnode ' + str(self.ncnode)
        runcmd = runcmd + ' --ncsize ' + str(self.ncsize)
        if options.split:
            runcmd = runcmd + ' --split '
        if options.compileonly:
            runcmd = runcmd + ' -x '
        if options.merge:
            runcmd = runcmd + ' --merge '
        if options.run:
            runcmd = runcmd + ' --run '
        runcmd = runcmd + ' ' + self.steering_file
        stdin = stdin.replace('<py_runcode>', runcmd)

        # ~~> Write to HPC_STDIN
        chdir(self.cas['wir'])
        put_file_content(stdin_file, stdin.split('\n'))

        # ~~> here you go run
        if not run_code(hpccmd, sortie):
            raise Exception([\
                  {'name':'run_cas',
                   'msg':'Did not seem to catch that error...'}])

        job_id = get_file_content(sortie)[0].strip()
        print('... Your simulation ('+self.steering_file+\
              ') has been launched through the queue.\n')
        print('    +> You need to wait for completion '\
              'before checking on results.\n')

        return job_id


    def run(self, options):
        """
        Running the study

        @param hpcpass (boolean) ???
        @param options (Values) options of runcode.py
        """
        # <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
        # ~~ Running the Executable ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # You need to do this if ...
        #     - options.split is out already
        #     - options.compileonly is out already
        #     - if options.run, obvisouly this is the main run of the executable
        # Inputs ...
        #     - runcmd if options.hpc
        #     - cas_files[name]['run'] and cas_files[name]['sortie'] otherwise
        # update mpi command if necessary
        if self.cfg['MPI'] != {}:
            self.cas['run'] = self.cas['mpi'].replace('<exename>',
                                                      self.cas['exe'])
        if self.cfg['HPC'] == {}:
            self.run_local()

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
        elif 'STDIN' not in self.cfg['HPC']:
            raise Exception([\
                  {'name':'run_cas',
                   'msg':'\nI would need the key hpc_stdin in you '\
                         'configuration so I can launch your simulation '\
                         'on the HPC queue.'}])
        elif 'EXCODE' in self.cfg['HPC']:
            self.run_hpc_exe(options)
        elif 'PYCODE' in self.cfg['HPC']:
            self.run_hpc_full(options)


    def merge(self, bypass):
        """
        Run gretel on file that need it
        """
        # ~~> Path
        pbin = path.join(self.cfg['root'], 'builds', self.cfgname, 'bin')
        execmd = get_gretel_cmd(pbin, self.cfg)\
                  .replace('<root>', self.cfg['root'])
        # ~~> Run GRETEL
        chdir(self.cas['wir'])
        # Global GEO file
        cas = self.cas
        g_geo, g_fmt_geo, g_bnd = get_glogeo(\
                cas['cas'],\
                self.mod_files[cas['code']]['in_files'])
        run_recollection(\
                execmd, cas['cas'], g_geo, g_fmt_geo, g_bnd,
                self.mod_files[cas['code']]['out_files'],
                self.ncsize, bypass)

        # Running it for coupled steering files
        for cplage in self.cas['with']:
            cas_cpl = self.cas['with'][cplage]
            g_geo, g_fmt_geo, g_bnd = get_glogeo(\
                    cas_cpl['cas'],\
                    self.mod_files[cas_cpl['code']]['in_files'])
            run_recollection(\
                    execmd, cas_cpl['cas'], g_geo, g_fmt_geo,
                    g_bnd, self.mod_files[cas_cpl['code']]['out_files'],
                    self.ncsize, bypass)

    def gather(self, sortie_file, nozip):
        """
        Gather back output files

        @param sortie_file (boolean) If True copying log from working_dir
        @param nozip (boolean) If False log files are zipped together
        """
        sortiefiles = []
        chdir(self.cas['wir'])
        # ~~> copying all primary result files
        cas = self.cas
        files = process_ecr(cas['cas'],
                            self.mod_files[cas['code']]['out_files'],
                            cas['dir'],
                            cas['sortie'],
                            self.ncsize)
        if sortie_file:
            sortiefiles.extend(files)
        # ~~> copying all coupled result files
        for cplage in cas['with']:
            cas_cpl = self.cas['with'][cplage]
            files = process_ecr(cas_cpl['cas'],
                                self.mod_files[cas_cpl['code']]['out_files'],
                                cas['dir'], None,
                                self.ncsize)
            if sortie_file:
                sortiefiles.extend(files)
        # ~~> zipping sortie files if necessary
        if not nozip and self.ncsize > 1 and sortie_file:
            zipsortie(sortiefiles[0])

        # ~~> post-processing the ARTEMIS animation file if necessary
        dico = self.mod_files[cas['code']]['dico']
        frgb = self.mod_files[cas['code']]['frgb']
        value, _ = get_key_word('FICHIER DE SURFACE LIBRE', cas['cas'],
                                dico, frgb)
        if self.code_name == 'artemis' and value != []:
            files = process_artnim(cas['cas'], cas['dir'],
                                   dico, frgb)

    def delete_working_dir(self):
        """
        Delete the working dir
        """
        chdir(self.cas['dir'])
        remove_directories(self.cas['wir'])

