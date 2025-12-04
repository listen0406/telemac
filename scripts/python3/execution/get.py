r""" @brief collection of get methods for runcode.py
"""

from os import path


def get_gretel_cmd(settings):
    """
    @brief Returns the command to execute GRETEL and its arguments

    @param settings (string): Configuration parameters

    @return execmd (string): the text string that will be executed
     on the system
    """
    pbin = path.join(settings['build'], 'bin')
    par_dir = pbin
    if settings['PARTEL'] != {}:
        if 'PATH' in settings['PARTEL']:
            par_dir = (
                settings['PARTEL']['PATH']
                .replace('<root>', settings['root'])
                .replace('<build>', pbin)
            )
    # ~~> GRETEL Executable
    execmd = path.join(par_dir, 'gretel')

    return execmd


def get_partel_cmd(settings, mpi_cmd):
    """
    @brief Returns the command to execute PARTEL and its arguments

    @param settings (string): Configuration parameters
    @param mpi_cmd (string): Command to execute in parallel

    @return execmd (string): the text string that will be executed
        on the system
    """
    pbin = path.join(settings['build'], 'bin')
    par_dir = pbin
    if settings['PARTEL'] != {}:
        if 'PATH' in settings['PARTEL']:
            par_dir = (
                settings['PARTEL']['PATH']
                .replace('<root>', settings['root'])
                .replace('<build>', pbin)
            )
    # ~~> Default call to PARTEL
    execmd = path.join(par_dir, 'partel < <partel.par> >> <partel.log>')
    # ~~> User defined call to PARTEL
    if settings['PARTEL'] != {}:
        if 'EXEC' in settings['PARTEL']:
            execmd = settings['PARTEL']['EXEC']
    # ~~> Replacement of known keys
    # <mpi_cmdexec> and <exename> should be known by now
    if settings['MPI'] != {}:
        execmd = execmd.replace('<mpi_cmdexec>', mpi_cmd).replace(
            '<exename>', ''
        )
    # <root> and <build> are part of the arguments
    execmd = execmd.replace('<root>', settings['root']).replace('<build>', par_dir)

    return execmd


def get_ncsize(cas):
    """
    @brief Get the number of processors for the case

    @param cas (string): name of the CAS file

    @return ncsize (int): number of processors for the CAS
    """

    # ~~ check keyword ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    ncsize = cas.get('PARALLEL PROCESSORS')

    return ncsize


def get_mpi_cmd(settings):
    """
    @brief Gets the MPI command to be executed from the config file

    @param settings (string): MPI parameters from the configuration file

    @return mpi_cmd (string): MPI command to be executed
    """
    # ~~> Executable
    mpi_cmd = settings['EXEC']
    # ~~> host file
    hostfile = ''
    if 'HOSTFILE' in settings:
        hostfile = settings['HOSTFILE']
    mpi_cmd = mpi_cmd.replace('<hostfile>', hostfile)
    # ~~> stdin file
    infile = ''
    if 'INFILE' in settings:
        infile = settings['INFILE']
    mpi_cmd = mpi_cmd.replace('<mpi_infile>', infile)

    return mpi_cmd


def get_hpc_cmd(settings):
    """
    @brief Gets the HPC command to be executed from the config file

    @param settings (string): HPC parameters from the configuration file,
                              either from EXCODE or PYCODE

    @return hpc_cmd (string): HPC command to be executed
    """
    # ~~> Executable
    if 'EXCODE' in settings:
        hpc_cmd = settings['EXCODE']
    elif 'PYCODE' in settings:
        hpc_cmd = settings['PYCODE']
    # ~~> script
    if 'STDIN' in settings:
        hpc_stdin = settings['STDIN'][0]
        hpc_cmd = hpc_cmd.replace('<hpc_stdin>', hpc_stdin)

    return hpc_cmd


def get_hpc_depend(settings):
    """
    @brief Gets the HPC jobs dependency (for example, only launch a job
        when the previous one has successfully terminated)

    @param settings (string): HPC parameters from the configuration file

    @return cfg_hpc['DEPEND'] (string): hpc_depend configuration in the CONFIG
        file
    """
    # ~~> Executable
    if 'DEPEND' in settings:
        return settings['DEPEND']

    return ''


def get_conlim(cas):
    """
    @brief Gets the name of file for boundary conditions in the working
    directory (defined in dictionary)


    @param cas (TelemacCas): name of the CAS file

    @return conlim: name of the conlim file (.cli)
    """
    # @TODO: Include in TelemacCas ?

    # ~~ look for conlim ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    conlim = ''
    for k in cas.in_files:
        if cas.in_files[k].split(';')[5] == 'CONLIM':
            conlim = cas.in_files[k].split(';')[1]
    return conlim


def get_glogeo(cas):
    """
    @brief Gets the GEO file for the whole domain out of the
        list of input files

    @param cas (string):  name of the CAS file

    @return glogeo: name of the glogeo file (.geo)
    @return fmtgeo: format of the glogeo file (serafin or med)
    @return globnd: name of the CONLIM file (.cli) associated to the
        GEO file. Warning; CONLIM and globnd are maybe the same file,
        actually.
    """

    # ~~ look for GLOBAL GEO ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    glogeo = ''
    fmtgeo = ''
    globnd = ''
    for k in cas.in_files:
        submit = cas.in_files[k].split(';')
        if submit[5][-4:] == 'GEOM':
            glogeo = submit[1]
            fmtgeo = get_file_format(cas, k)
        if submit[5] == 'CONLIM':
            globnd = submit[1]

    return glogeo, fmtgeo, globnd


def get_file_format(cas, file_kind):
    """
    Get the file format corresponfing to a given file kind (geometry,
    results...)

    @param cas (TelemacCas) A steering file
    @param file_kind (str) A file type ('GEOMETRY FILE', 'RESULTS FILE'...)

    @return str The file format. Defaults to SERAFIN.
    """

    # Loop on all the keywords in the steering file
    for keyword in cas.values:
        # The keyword we are looking for contains both the file kind
        # and the word FORMAT (same word in French and English)
        if file_kind in keyword and ('FORMAT ' in keyword or
                                     ' FORMAT' in keyword):
            return cas.values[keyword]

    # Default to SERAFIN if there is no format keyword
    return 'SERAFIN'


def get_partitioner(partitioner):
    """
    Return the partitioner to use in partel

    @param partitioner (string) string containing name of partitioner

    @return (int) Integer value associated to the partitioner
    """
    part2int = {"METIS": 1, "SCOTCH": 2, "PARMETIS": 3,
                "PTSCOTCH": 4}
    # If the key in not in the steering file we use metis
    i_part = 1 if partitioner == '' else part2int[partitioner]

    return i_part
