#!/usr/bin/env python
# Class Telemac2d import
from TelApy.api.t2d import Telemac2d
from mpi4py import MPI
from os import  path,environ
from optparse import OptionParser
from parsers.parserKeywords import scanCAS,readCAS,getKeyWord,setKeyValue,scanDICO,getIOFilesSubmit
from utils.files import getFileContent
import shutil

def PartitionStep(t2d,ncsize,casFile):
    """
       Partition function

       :param: t2d is the instance Telemac
       :param: ncsize keyword to know the number of core for the Telemac computation
       :param: casFile name of the Telemac steering file
    """
    dicoFile = path.join(environ['HOMETEL'],'sources', 'telemac2d','telemac2d.dico')
    frgb,dico = scanDICO(dicoFile)
    iFS,_ = getIOFilesSubmit(frgb,dico)
    cas = readCAS(scanCAS(getFileContent(casFile)),dico,frgb)
    value,defaut = getKeyWord('BOUNDARY CONDITIONS FILE',cas,dico,frgb)
    cli_file = value[0].strip("'")

    sec_file=' '
    weirs_file = ' '
    zone_file = ' '
    type_s = 0

    value,defaut = getKeyWord('SECTIONS INPUT FILE',cas,dico,frgb)
    if value!= []:
        sec_file =value[0].strip("'")
    value,defaut = getKeyWord('ZONES FILE',cas,dico,frgb)
    if value!= []:
        zone_file =value[0].strip("'")

    value,defaut = getKeyWord('WEIRS DATA FILE',cas,dico,frgb)
    if value!= []:
        weirs_file =value[0].strip("'")
        value,defaut = getKeyWord('TYPE OF WEIRS',cas,dico,frgb)
        if value != []:
            type_s = value[0]
        else:
            type_s = defaut[0]
        if type_s != 2:
            weirs_file = ' '
            

    for key in iFS:
        value,defaut = getKeyWord(key,cas,dico,frgb)
        if value != []:
            ffile=value[0].strip("'")
            if key =='GEOMETRY FILE':
                ierr = t2d.api_inter.run_partel(t2d.my_id,ffile,cli_file,ncsize,1,'SERAFIN ',sec_file,zone_file,weirs_file)
            elif iFS[key].split(';')[5][0:7] == 'SELAFIN':  
                ierr = t2d.api_inter.run_partel(t2d.my_id,ffile,cli_file,ncsize,1,'SERAFIN ',' ',' ',' ')
            elif iFS[key].split(';')[5][0:7] == 'PARAL' or (key =='WEIRS DATA FILE' and type_s==1):
                for i in range(ncsize):
                    shutil.copyfile(ffile,ffile+'{0:05d}-{1:05d}'.format(ncsize-1,i))

def RunTelemac(t2d,comm):
##    Telemac Steering file reading
##        self.t2d = Telemac2d(self.casFile,user_fortran =self.UserForFile[1:len(self.UserForFile)-1])
    t2d.set_case()
##    ResFile = t2d.get("MODEL.RESULTFILE")
##    t2d.set("MODEL.RESULTFILE",ResFile+'_api')
    t2d.init_state_default()
    t2d.run_all_time_steps() 
    comm.Barrier()
    t2d.finalize()


def ConcatenationStep(t2d,ncsize,casFile):
    """
       Concatenate function

       :param: t2d is the instance Telemac
       :param: ncsize keyword to know the number of core for the Telemac computation
       :param: casFile name of the Telemac steering file
    """
    dicoFile = path.join(environ['HOMETEL'],'sources', 'telemac2d','telemac2d.dico')
    frgb,dico = scanDICO(dicoFile)
    _,oFS = getIOFilesSubmit(frgb,dico)
    cas = readCAS(scanCAS(getFileContent(casFile)),dico,frgb)
    value,defaut = getKeyWord('GEOMETRY FILE',cas,dico,frgb)
    geo_file = value[0].strip("'")
    for key in oFS:
        value,defaut = getKeyWord(key,cas,dico,frgb)
        if value != []:
            ffile=value[0].strip("'")
            if oFS[key].split(';')[5][0:7] == 'SELAFIN':  
                ierr = t2d.api_inter.run_gretel(t2d.my_id,geo_file,'SERAFIN ',ffile,'SERAFIN ',ncsize,0)

if __name__=="__main__":

# Define a parser for the program options
    parser = OptionParser("Usage: %prog input-file-name -o output-file-name [options]\n"+
         "Example: template.py -i t2d.gouttedo.cas -f t2d.gouttedo.f -o r2d_gouttedo.slf")
   # output name option
    parser.add_option("-o","--output-file",
             type="string",
             dest="outputFile",
             default="",
             help="name of the output file")
   # output fomrat
    parser.add_option("-f","--fortran-file",
             type="string",
             dest="fortranFile",
             default="",
             help="name of the fortran file")
   # output fomrat
    parser.add_option("-i","--input-format",
             type="string",
             dest="inputFile",
             default="",
             help="name of the input format")
   # reading the options
    options, args = parser.parse_args()

    casFile = options.inputFile
    forFile = options.fortranFile
# Creation of the instance Telemac2d
    comm = MPI.COMM_WORLD
    if forFile!='':
        t2d = Telemac2d(casFile,user_fortran=forFile,comm=comm)
    else:
        t2d = Telemac2d(casFile,comm=comm)
    ierr = 0
    rank = comm.Get_rank()
    ncsize = comm.Get_size()
# Running partel
    if ( rank == 0 and ncsize > 1):
        PartitionStep(t2d,ncsize,casFile)
    comm.Barrier()
# Running telemac
    RunTelemac(t2d,comm)
# Running gretel
    if ( rank == 0 and ncsize > 1):
        ConcatenationStep(t2d,ncsize,casFile)
# Instance delete
    del(t2d)
