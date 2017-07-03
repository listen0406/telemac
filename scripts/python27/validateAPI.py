#!/usr/bin/env python

from TelApy.api.t2d import Telemac2d
import numpy as np
import os
import sys
import glob
import shutil
import argparse
import filecmp
from os import path, sep, walk, chdir, remove, environ, mkdir, \
               listdir, getcwd
from config import parseConfigFile
# ~~> dependencies towards other pytel/modules
from utils.messages import MESSAGES, filterMessage, banner
from parsers.parserKeywords import scanCAS,readCAS,getKeyWord,setKeyValue,scanDICO,getIOFilesSubmit
from utils.files import getFileContent

def main(config_name, config_file, root_dir, validation_directory,example,clean,ncsize):
    """
       Main function

       :param: config_name Name of the telemac configuration
       :param: config_file Name of the configuration file
       :param: root_dir Path to the root folder of telemac
       :param: validation_directory name of the example repository to validate
       :param: example case to compute
       :param: clean keyword to know if or not the tmp directory are remove after validation
       :param: ncsize keyword to know the number of core for the Telemac computation       
    """

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Environment ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # path to the root
    hometel = ''
    if 'HOMETEL' in environ:
        hometel = environ['HOMETEL']
    if root_dir == '':
        root_dir = hometel
    # user configuration name
    usetelcfg = ''
    if 'USETELCFG' in environ:
        usetelcfg = environ['USETELCFG']
    if config_name == '':
        config_name = usetelcfg
    # user configuration file
    systelcfg = path.join(hometel, 'configs')
    if 'SYSTELCFG' in environ:
        systelcfg = environ['SYSTELCFG']
    if config_file != '':
        systelcfg = config_file
    if path.isdir(systelcfg):
        systelcfg = path.join(systelcfg, 'systel.cfg')
    config_file = systelcfg

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    if not path.isfile(config_file):
        print '\nNot able to get to the configuration file: '\
              + config_file + '\n'
        dircfg = path.abspath(path.dirname(config_file))
        if path.isdir(dircfg):
            print ' ... in directory: ' + dircfg + '\n ... use instead: '
            _, _, filenames = walk(dircfg).next()
            for fle in filenames:
                _, tail = path.splitext(fle)
                if tail == '.cfg':
                    print '    +> ', fle
        raise Exception('Error in configuration file')

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reporting errors ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    xcptss = MESSAGES()
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Works for all configurations unless specified ~~~~~~~~~~~~~~~
    cfgs = parseConfigFile(config_file, config_name)

    for cfgname in cfgs:
        # still in lower case
        if not cfgs[cfgname].has_key('root'):
            cfgs[cfgname]['root'] = root_dir
        # parsing for proper naming
        #cfg = parseConfig_CompileTELEMAC(cfgs[cfgname])
        print '\n\n'+'\n'.join(banner(cfgname))
    return xcptss

def CopyFileToTmp(TestCasePath):
    """
       CopyFileToTmp function

       :param: path to the test case to validate
    """

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    if not path.exists(TestCasePath +sep+'tmp'):
        mkdir(TestCasePath +sep+'tmp')
    chdir(TestCasePath +sep+'tmp')

    dicoFile = path.join(environ['HOMETEL'],'sources', ARGS.validationFolder,ARGS.validationFolder+'.dico')
    frgb,dico = scanDICO(dicoFile)
    iFS,oFS = getIOFilesSubmit(frgb,dico)
    casFilesPath = glob.glob(TestCasePath +sep+'*.cas')
    list_file = [] 
    for casFile in casFilesPath:
        shutil.copyfile(casFile,path.basename(casFile))
        cas = readCAS(scanCAS(getFileContent(casFile)),dico,frgb)
        user_fortran = None
        value,defaut = getKeyWord('EQUATIONS',cas,dico,frgb)
        if value == []:
            value =  defaut
        if value[0].strip("'")==defaut[0].strip("'"):
            for key in iFS:
                value,defaut = getKeyWord(key,cas,dico,frgb)
                if value != []:
                    ffile=value[0].strip("'")
                    if 'FORTRAN' in key:
                        if path.exists(TestCasePath+sep+'tmp'+sep+ffile):
                            shutil.rmtree(TestCasePath+sep+'tmp'+sep+ffile)
                        user_fortran = ffile
                        shutil.copytree(TestCasePath+sep+ffile,ffile)
                    else:
                        shutil.copyfile(TestCasePath+sep+ffile,ffile)
            list_file.append((path.basename(casFile),user_fortran))
    return list_file

def getNameResultFile(Cas):
    """
       getNameResultFile Function

       :param: name of the telemac steering file
    """
    dicoFile = path.join(environ['HOMETEL'],'sources', 'telemac2d','telemac2d.dico')
    frgb,dico = scanDICO(dicoFile)
    _,oFS = getIOFilesSubmit(frgb,dico)
    cas = readCAS(scanCAS(getFileContent(Cas)),dico,frgb)
    value,defaut = getKeyWord('RESULTS FILE',cas,dico,frgb)
    res_file = value[0].strip("'")
    return res_file

if __name__ == "__main__":
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print '\n\nLoading Options and Configurations\n'+72*'~'+'\n'
    PARSER = argparse.ArgumentParser(\
        description='Make the validation of Telemac-Mascaret API '\
            'and/or executable using the API')
    PARSER.add_argument(\
        "-c", "--configname",
        dest='configName',
        default="",
        help="specify configuration name, default is randomly \
                    found in the configuration file")
    PARSER.add_argument(\
        "-f", "--configfile",
        dest='configFile',
        default="",
        help="specify configuration file, default is systel.cfg")
    PARSER.add_argument(\
        "-r", "--rootdir",
        dest='rootDir',
        default="",
        help="specify the root, default is taken from config file")
    PARSER.add_argument(\
        "-v", "--valdir",
        dest='validationFolder',
        default="telemac2d",
        help="specify the folder to validate")
    PARSER.add_argument(\
        "-e", "--example",
        dest='example',
        #            default="gouttedo",
        default="",
        help="specify the name of the test case to compute")
    PARSER.add_argument(\
        "-cl", "--clean",
        dest='clean',
        default="yes",
        help="specify if or not the Tmp folder must be clean")
    PARSER.add_argument(\
        "-n", "--ncsize",
        dest='ncsize',
        default="1",
        help="Specify the number of cores for the computation")
    ARGS = PARSER.parse_args()

# Running main function
    XCPTS = main(ARGS.configName, ARGS.configFile, ARGS.rootDir,
                 ARGS.validationFolder,ARGS.example,ARGS.clean,ARGS.ncsize)
    
    if path.exists('ValidationTelApy.log'):
        remove('ValidationTelApy.log')
    fichier = open('ValidationTelApy.log','a')
    fichier.write("-----Listing Validation TelApy-------\n")
    
    if ARGS.validationFolder == 'telemac2d':
        pathtotestcase = path.join(environ['HOMETEL'], 'examples', ARGS.validationFolder)
        listTestCase = []
        if ARGS.example != '':
            listTestCase.append(ARGS.example)
        else:
            listTestCase = listdir(pathtotestcase)
# Remove Sequential Test case hydraulic_jump,wesel,convergence
            listTestCase.remove('hydraulic_jump')
            listTestCase.remove('wesel')
            listTestCase.remove('delwaq')
            listTestCase.remove('convergence')
            listTestCase.remove('ruptmoui')
# Remove weirs pb to debug
            listTestCase.remove('weirs')
            listTestCase.remove('dambreak')
            listTestCase.remove('estimation')
            listTestCase.remove('pluie')
        for i in listTestCase:
            print '<><><><><><><><><><><><>>>>>>',i
            fichier.write('Lancement du cas test '+i+'\n')
            list_file=CopyFileToTmp(pathtotestcase+sep+i)
            chdir(pathtotestcase+sep+i+sep+'tmp')
            for cas,fortran in list_file:
# Running Telemac based on TelApy
                shutil.copyfile(path.join(environ['HOMETEL'], 'scripts','python27')+sep+'template.py',getcwd()+sep+'template.py')
###                fichier.write('mpirun -n '+ARGS.ncsize+' '+'template.py'+'\n')
                if fortran!=None:
                    os.system('mpirun -n '+ARGS.ncsize+' '+'template.py'+' -i '+cas+' -f '+fortran)
                else:
                    os.system('mpirun -n '+ARGS.ncsize+' '+'template.py'+' -i '+cas)
                ResFile = getNameResultFile(cas)
                shutil.move(ResFile,ResFile+'_api')
###                fichier.write('fin normal du cas en mode API '+cas+'\n')
# Running Telemac based on TelApy
# Running Telemac based on classical way
###                fichier.write('telemac2d.py --ncsize='+ARGS.ncsize+' '+str(cas)+'\n')
                os.system('telemac2d.py --ncsize='+ARGS.ncsize+' '+cas)
###                fichier.write('fin normal du cas en mode classique '+cas+'\n')
# Running Telemac based on classical way
# Result comparison between api and classical Telemac computation
                Compare = filecmp.cmp(ResFile,ResFile+'_api')
                if Compare==True:
                    fichier.write(str(cas)+'                       PASSED'+'\n')
                else:
                    fichier.write(str(cas)+'                       FAILED'+'\n')
            if ARGS.clean == 'yes':
                chdir(pathtotestcase+sep+i)
                shutil.rmtree(pathtotestcase+sep+i+sep+'tmp')
                
        fichier.write('my work is done '+'\n')
        
