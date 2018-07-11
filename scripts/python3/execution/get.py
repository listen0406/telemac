r""" @brief collection of get methods for runcode.py
"""

from __future__ import print_function
from os import path
from execution.parserKeywords import getKeyWord

def getGretelCmd(pbin, cfg):
    """
    @brief Returns the command to execute GRETEL and its arguments

    @param pbin (string): path to partel executable from root
    @param cfg (string):  configuration file information

    @return execmd (string): the text string that will be executed on the system
    """
    # ~~> Temporary variable to keep pbin unchanged
    PARDir = pbin
    if cfg['PARTEL'] != {}:
        if 'PATH' in cfg['PARTEL']:
            PARDir = cfg['PARTEL']['PATH'].replace('<root>', cfg['root'])\
                                                    .replace('<config>', pbin)
    # ~~> GRETEL Executable
    execmd = path.join(PARDir, 'gretel'+cfg['SYSTEM']['sfx_exe'])

    return execmd


def getPartelCmd(pbin, cfg, CASFile):
    """
    @brief Returns the command to execute PARTEL and its arguments

    @param pbin (string): path to to partel executable from root
    @param cfg (string): configuration file information
    @param CASFile (string): steering file information

    @return execmd (string): the text string that will be executed
        on the system
    """
    # ~~> Temporary variable to keep pbin unchanged
    PARDir = pbin
    if cfg['PARTEL'] != {}:
        if 'PATH' in cfg['PARTEL']:
            PARDir = cfg['PARTEL']['PATH'].replace('<root>', cfg['root'])\
                                                    .replace('<config>', pbin)
    # ~~> Default call to PARTEL
    execmd = path.join(pbin, 'partel'+cfg['SYSTEM']['sfx_exe']+\
                                     ' < PARTEL.PAR >> <partel.log>')
    # ~~> User defined call to PARTEL
    if cfg['PARTEL'] != {}:
        if 'EXEC' in cfg['PARTEL']:
            execmd = cfg['PARTEL']['EXEC']
    # ~~> Replacement of known keys
    # <mpi_cmdexec> and <exename> should be known by now
    if cfg['MPI'] != {}:
        execmd = execmd.replace('<mpi_cmdexec>', CASFile['mpi'])\
                            .replace('<exename>', '')
    # <root> and <config> are part of the arguments
    execmd = execmd.replace('<root>', cfg['root']).replace('<config>', PARDir)

    return execmd


def getNCSIZE(cas, dico, frgb):
    """
    @brief Get the number of processors for the case

    @param cas (string): name of the CAS file
    @param dico (string): name of the dictionnary file
    @param frgb (int): language of CAS file, 1: French; 2: English

    @return ncsize (int): number of processors for the CAS
    """

    # ~~ check keyword ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    value, defaut = getKeyWord('PROCESSEURS PARALLELES', cas, dico, frgb)
    ncsize = 0
    if value != []:
        ncsize = value[0]
    elif defaut != []:
        ncsize = int(defaut[0])

    return ncsize

def getMPICommand(cfgMPI):
    """
    @brief Gets the MPI command to be executed from the config file

    @param cfgMPI (string): MPI EXEC command in the config file

    @return mpiCmd (string): MPI command to be executed
    """
    # ~~> Executable
    mpiCmd = cfgMPI['EXEC']
    # ~~> host file
    hostfile = ''
    if 'HOSTFILE' in cfgMPI:
        hostfile = cfgMPI['HOSTFILE']
    mpiCmd = mpiCmd.replace('<hostfile>', hostfile)
    # ~~> stdin file
    infile = ''
    if 'INFILE' in cfgMPI:
        infile = cfgMPI['INFILE']
    mpiCmd = mpiCmd.replace('<mpi_infile>', infile)

    return mpiCmd

def getHPCCommand(cfgHPC):
    """
    @brief Gets the HPC command to be executed from the config file

    @param cfgHPC (string): HPC configuration in the CONFIG file,
           either from EXCODE or PYCODE

    @return hpcCmd (string): HPC command to be executed
    """
    # ~~> Executable
    if 'EXCODE' in cfgHPC:
        hpcCmd = cfgHPC['EXCODE']
    elif 'PYCODE' in cfgHPC:
        hpcCmd = cfgHPC['PYCODE']
    # ~~> script
    if 'STDIN' in cfgHPC:
        hpc_stdin = cfgHPC['STDIN'][0]
        hpcCmd = hpcCmd.replace('<hpc_stdin>', hpc_stdin)

    return hpcCmd

def getHPCDepend(cfgHPC):
    """
    @brief Gets the HPC jobs dependency (for example, only launch a job
        when the previous one has successfully terminated, see
        systel.cis-hydra.cfg)

    @param cfgHPC (string): HPC configuration in the CONFIG file

    @return cfgHPC['DEPEND'] (string): hpc_depend configuration in the CONFIG
        file
    """
    # ~~> Executable
    if 'DEPEND' in cfgHPC:
        return cfgHPC['DEPEND']
    else:
        return ''

def getCONLIM(cas, iFiles):
    """
    @brief Gets the CONLIM file for boundary conditions out of the
        list of input files

    @param cas (string):  name of the CAS file
    @param iFiles (list): list of the input files for the CAS

    @return CONLIM: name of the CONLIM file (.cli)
    """

    # ~~ look for CONLIM ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    CONLIM = ''
    for k in cas[1][0]:
        if k in iFiles:
            if iFiles[k].split(';')[5] == 'CONLIM':
                CONLIM = iFiles[k].split(';')[1]
    return CONLIM

def getGLOGEO(cas, iFiles):
    """
    @brief Gets the GEO file for the whole domain out of the
        list of input files

    @param cas (string):  name of the CAS file
    @param iFiles (list): list of the input files for the CAS

    @return GLOGEO: name of the GLOGEO file (.geo)
    @return FMTGEO: format of the GLOGEO file (serafin or med)
    @return GLOBND: name of the CONLIM file (.cli) associated to the
        GEO file. Warning; CONLIM and GLOBND are maybe the same file,
        actually.
    """

    # ~~ look for GLOBAL GEO ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    GLOGEO = ''
    FMTGEO = ''
    GLOBND = ''
    for k in cas[1][0]:
        if k in iFiles:
            if iFiles[k].split(';')[5][-4:] == 'GEOM':
                GLOGEO = iFiles[k].split(';')[1]
                FMTGEO = getFileFormat(cas, k)
            if iFiles[k].split(';')[5] == 'CONLIM':
                GLOBND = iFiles[k].split(';')[1]

    return GLOGEO, FMTGEO, GLOBND

def getFileFormat(cas, keyword):
    """
    Search in a cas object for the format key word
    associated with the keyword in argument
    """
    i = 0
    # Loop on all the keywords in the cas file
    for k in cas[1][0]:
        # The keyword we are searching for contains both the keyword 'keyword'
        # and the word FORMAT (same word in french and english)
        if keyword in k and ('FORMAT ' in k or ' FORMAT' in k):
            return cas[1][1][i][0].strip("'\"")
        else:
            i = i + 1
    # By default if there is no format keyword the file is SERAFIN
    return 'SERAFIN'


