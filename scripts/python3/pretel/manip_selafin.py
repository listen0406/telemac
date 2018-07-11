r"""@author Sebastien E. Bourban

"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from os import path
import numpy as np
# ~~> dependencies towards other modules

from compilation.parserFortran import cleanQuotes
from formats.parserLQD import LQD
from formats.parserKenue import InS
from utils.files import moveFile
from pretel.meshes import tessellatePoly
from formats import convertUTM as utm

from formats.SELAFINS import SELAFINS
from formats.SELAFIN import SELAFIN
from pretel.scanSELAFIN import scanSELAFIN
from pretel.alterSELAFIN import alterSELAFIN
from pretel.chopSELAFIN import chopSELAFIN
from pretel.crunchSELAFIN import crunchSELAFIN
from pretel.scanSPECTRAL import scanSPECTRAL
from pretel.subSELAFIN import subSELAFIN
from pretel.calcsSELAFIN import calcsSELAFIN
from pretel.transfSELAFIN import transfSELAFIN

def scan(options):
    """
    Scan of a file
    """
    slf_files = options.args
    for slf_file in slf_files:
        #/!\ TODO: possible use of os.path.relpath() and
        #      comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception('\nCould not find '
                            'the file named: {}'.format(slf_file))
        print('\n\nScanning ' + path.basename(slf_file) + ' within ' + \
                path.dirname(slf_file) + '\n'+'~'*72+'\n')
        vrs = options.xvars
        if options.xvars != None:
            vrs = cleanQuotes(options.xvars.replace('_', ' '))
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = scanSELAFIN(slf_file, times=times, vrs=vrs)
        slf.printHeader()
        if options.core:
            slf.printCore()
        else:
            slf.printTimeSummary()


def spec(options):
    """
    Spectral file
    """
    slf_files = options.args
    for slf_file in slf_files:

        #/!\ TODO: possible use of os.path.relpath() and
        #    comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception('\nCould not find '
                            'the file named: {}'.format(slf_file))
        print('\n\nScanning ' + path.basename(slf_file) + ' within ' + \
                path.dirname(slf_file) + '\n'+'~'*72+'\n')
        vrs = options.xvars
        if options.xvars != None:
            vrs = cleanQuotes(options.xvars.replace('_', ' '))
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = scanSPECTRAL(slf_file, times=times, vrs=vrs)
        slf.printHeader()
        if options.core:
            slf.printCore(int(options.accuracy))
        else:
            slf.printTimeSummary()


def chop(options):
    """
    Chopping of a file
    """
    root_file = None
    if not options.freplace:
        if not options.parallel:
            if len(options.args) != 2:
                raise Exception('\nThe code "chop" (without --replace) '
                                'here requires 2 file names\n')
            slf_files = [options.args[0]]
            out_file = options.args[1]
        else:
            if len(options.args) != 3:
                raise Exception('\nThe code "chop" (without --replace) '
                                'here requires 2 file names and '
                                '1 file root name for the partition\n')
            slf_files = [options.args[0]]
            root_file = options.args[1]
            out_file = options.args[2]
    else:
        slf_files = options.args
        out_file = "chop-tmp.slf"

    for slf_file in slf_files:

        #/!\ TODO: possible use of os.path.relpath()
        #      and comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception('\nCould not find the file named: {}'.format(slf_file))
        print('\n\nChoping ' + path.basename(slf_file) + ' within ' + \
                path.dirname(slf_file) + '\n'+'~'*72+'\n')
        vrs = options.xvars
        if options.xvars != None:
            vrs = cleanQuotes(options.xvars.replace('_', ' '))
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = chopSELAFIN(slf_file, times=times, vrs=vrs, root=root_file)
        if options.eswitch:
            slf.alterEndian()
        if options.fswitch:
            slf.alterFloat()

        slf.putContent(out_file)

        if options.freplace:
            moveFile(out_file, slf_file)


def alter(options):
    """
    Modifications in the file
    """
    root_file = None
    if not options.freplace:
        if not options.parallel:
            if len(options.args) != 2:
                raise Exception('\nThe code "alter" (without --replace) '
                                'requires 2 file names\n')
            slf_files = [options.args[0]]
            out_file = options.args[1]
        else:
            if len(options.args) != 3:
                raise Exception ('\nThe code "alter" (without --replace) '
                                 'here requires 2 file names and '
                                 '1 file root name for the partition\n')
            slf_files = [options.args[0]]
            root_file = options.args[1]
            out_file = options.args[2]
    else:
        slf_files = options.args
        out_file = "chop-tmp.slf"

    for slf_file in slf_files:
        #/!\ TODO: possible use of os.path.relpath() #
        # and comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception ('\nCould not find the file named: {}'.format(slf_file))
        print('\n\nAltering ' + path.basename(slf_file) + ' within ' + \
                path.dirname(slf_file) + '\n'+'~'*72+'\n')
        vrs = options.xvars
        if options.xvars != None:
            vrs = cleanQuotes(options.xvars.replace('_', ' '))
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = alterSELAFIN(slf_file, times=times, vrs=vrs, root=root_file)
        if options.atitle != None:
            slf.alterTITLE(options.atitle)
        if options.areset:
            slf.alterTIMES(pT=-slf.slf.tags['times'][0])
        if options.adate != None:
            slf.alterDATETIME(date=options.adate.split('-'))
        if options.atime != None:
            slf.alterDATETIME(time=options.atime.split(':'))
        if options.aswitch:
            slf.switchVARS()
        if options.eswitch:
            slf.alterEndian()
        if options.fswitch:
            slf.alterFloat()
        if options.aname != None:
            slf.alterVARS(options.aname)
        slf.alterTIMES(mT=float(options.atm), pT=float(options.atp))
        slf.alterMESH(mX=float(options.axm), pX=float(options.axp),
                      mY=float(options.aym), pY=float(options.ayp))
        if options.azname != None:
            slf.alterVALUES(options.azname,
                            mZ=float(options.azm), pZ=float(options.azp))
        if options.sph2ll != None:
            radius = 6371000.
            long0, lat0 = options.sph2ll.split(":")
            long0 = np.deg2rad(float(long0))
            lat0 = np.deg2rad(float(lat0))
            const = np.tan(lat0/2. + np.pi/4.)
            slf.slf.MESHX = np.rad2deg(slf.slf.MESHX/radius + long0)
            expo = np.exp(slf.slf.MESHY/radius)
            slf.slf.MESHY = np.rad2deg(2.*np.arctan(const*expo) - np.pi/2.)
        if options.ll2sph != None:
            radius = 6371000.
            long0, lat0 = options.ll2sph.split(":")
            long0 = np.deg2rad(float(long0))
            lat0 = np.deg2rad(float(lat0))
            slf.slf.MESHX = radius * (np.deg2rad(slf.slf.MESHX) - long0)
            slf.slf.MESHY = radius * \
                      (np.log(np.tan(np.deg2rad(slf.slf.MESHY)/2. + np.pi/4.)) \
                              - np.log(np.tan(lat0/2. + np.pi/4.)))
        if options.ll2utm != None:
            zone = int(options.ll2utm)
            slf.slf.MESHX, slf.slf.MESHY, zone = \
                      utm.fromLatLong(slf.slf.MESHX, slf.slf.MESHY, zone)
        if options.utm2ll != None:
            zone = int(options.utm2ll)
            slf.slf.MESHX, slf.slf.MESHY = \
                      utm.toLatLong(slf.slf.MESHX, slf.slf.MESHY, zone)

        slf.putContent(out_file)

        if options.freplace:
            moveFile(out_file, slf_file)


def merge(options):
    """
    Merging two selafin files
    """
    root_file = None
    if not options.parallel:
        if len(options.args) < 3:
            raise Exception('\nThe code "merge" requires '
                            'at leat 2 file names, aside '
                            'from the options\n')
        slf_files = options.args[0:len(options.args)-1]
        out_file = options.args[len(options.args)-1]

        slfs = SELAFINS()
        print('\n\nMerging into ' + path.basename(out_file) + ' within ' + \
                path.dirname(out_file) + '\n'+'~'*72+'\n')
        for slf_file in slf_files:
             #/!\ TODO: possible use of os.path.relpath()
             #   and comparison with os.getcwd()
            slf_file = path.realpath(slf_file)
            if not path.exists(slf_file):
                raise Exception('\nCould not find '
                                'the file named: {}'.format(slf_file))
            slfs.add(slf_file)

        slfs.putContent(out_file)

    else:
        if len(options.args) != 3:
            raise Exception('\nThe code "merge" here requires '
                            '2 file names and '
                            '1 file root name for the partition\n')
        slf_file = options.args[0]
        root_file = options.args[1]
        out_file = options.args[2]

        print('\n\nMerging into ' + path.basename(out_file) + ' within ' \
                + path.dirname(out_file) + '\n'+'~'*72+'\n')
        #/!\ TODO: possible use of os.path.relpath()
        #     and comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception('\nCould not find '
                            'the file named: {}'.format(slf_file))

        vrs = options.xvars
        if options.xvars != None:
            vrs = cleanQuotes(options.xvars.replace('_', ' '))
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = alterSELAFIN(slf_file, times=times, vrs=vrs, root=root_file)
        if options.atitle != None:
            slf.alterTITLE(options.atitle)
        if options.areset:
            slf.alterTIMES(pT=-slf.slf.tags['times'][0])
        if options.adate != None:
            slf.alterDATETIME(date=options.adate.split('-'))
        if options.atime != None:
            slf.alterDATETIME(time=options.atime.split(':'))
        if options.aswitch:
            slf.switchVARS()
        if options.eswitch:
            slf.alterEndian()
        if options.fswitch:
            slf.alterFloat()
        if options.aname != None:
            slf.alterVARS(options.aname)
        slf.alterTIMES(mT=float(options.atm), pT=float(options.atp))
        slf.alterMESH(mX=float(options.axm), pX=float(options.axp),
                      mY=float(options.aym), pY=float(options.ayp))
        if options.azname != None:
            slf.alterVALUES(options.azname,
                            mZ=float(options.azm), pZ=float(options.azp))

        slf.putContent(out_file)

def diff(options):
    """
    diff between two serafin files
    """
    if len(options.args) < 2:
        raise Exception('\nThe code "diff" uses a minimum of '
                        '3 argumensts, aside from the options\n')
    slf_files = options.args[0:len(options.args)-1]
    out_file = options.args[len(options.args)-1]

    slfs = SELAFINS()
    print('\n\nDifferences into {}\n{}\n'.format(path.basename(out_file),'~'*72))
    for slf_file in slf_files:
        #/!\ TODO: possible use of os.path.relpath()
        #    and comparison with os.getcwd()
        slf_file = path.realpath(slf_file)
        if not path.exists(slf_file):
            raise Exception('\nCould not find '
                            'the file named: {}'.format(slf_file))
        slfs.add(slf_file)
    slfs.putContent(out_file)


def sample(options):
    """
    Set liquid boundary file from a selafin file
    """
    root_file = None
    if not options.parallel:
        if len(options.args) < 3:
            raise Exception('\nThe code "sample" requires '
                            'at least 2 file names and '
                            'one series of node numbers\n')
        slf_file = options.args[0]
        out_file = options.args[1]
        nod_list = []
        for nod in options.args[2].split(" "):
            nod_list.append(int(nod))
    else:
        if len(options.args) != 4:
            raise Exception('\nThe code "sample" here '
                            'requires 2 file names, '
                            '1 file root name for the partition and '
                            '1 series of node numbers\n')
        slf_file = options.args[0]
        root_file = options.args[1]
        out_file = options.args[2]
        nod_list = []
        for nod in options.args[3].split(" "):
            nod_list.append(int(nod))

    #/!\ TODO: possible use of os.path.relpath()
    # and comparison with os.getcwd()
    slf_file = path.realpath(slf_file)
    if not path.exists(slf_file):
        raise Exception('\nCould not find the file named: '
                        '{}'.format(slf_file))
    print('\n\nSample ' + path.basename(slf_file) + ' within ' + \
            path.dirname(slf_file) + '\n'+'~'*72+'\n')
    vrs = options.xvars
    if options.xvars != None:
        vrs = cleanQuotes(options.xvars.replace('_', ' '))
    times = (int(options.tfrom), int(options.tstep), int(options.tstop))
    slf = chopSELAFIN(slf_file, times=times, vrs=vrs, root=root_file)

    lqd = LQD(vars=[zip(slf.slf.VARNAMES, slf.slf.VARUNITS), nod_list],
              date=slf.slf.DATETIME, times=slf.slf.tags['times'],
              series=slf.getSERIES(nod_list))
    lqd.putContent(out_file)

def subdivide(options):
    """
    Subdivide a mesh
    """
    if not options.freplace:
        if len(options.args) != 2:
            raise Exception('\nThe code "subdivide" '
                            '(without --replace) here '
                            'requires 2 file names\n')
        slf_file = options.args[0]
        out_file = options.args[1]
    else:
        if len(options.args) != 1:
            raise Exception('\nThe code "subdivide" (with --replace) '
                            'here requires 1 file name at a time\n')
        slf_file = options.args[0]
        out_file = "subdivide-tmp.slf"

    slf_file = path.realpath(slf_file)
    if not path.exists(slf_file):
        raise Exception('\nCould not find'
                        ' the file named: '.format(slf_file))
    print('\n\nSubdividing ' + path.basename(slf_file) + ' within ' + \
            path.dirname(slf_file) + '\n'+'~'*72+'\n')
    slf = subSELAFIN(slf_file)
    slf.putContent(out_file)

    if options.freplace:
        moveFile(out_file, slf_file)


def tesselate(options):
    """
    Generate a mesh from a polygon
    """
    if not options.freplace:
        if len(options.args) != 2:
            raise Exception('\nThe code "tessellate" here '
                            'requires one i2s/i3s file and '
                            'one output slf file\n')
        i3s_file = options.args[0]
        out_file = options.args[1]
    else:
        if len(options.args) != 1:
            raise Exception('\nThe code "tessellate" here '
                            'requires one i2s/i3s file\n')
        i3s_file = options.args[0]
        head, _ = path.splitext(i3s_file)
        out_file = head+'.slf'

    i3s_file = path.realpath(i3s_file)
    if not path.exists(i3s_file):
        raise Exception('\nCould not find '
                        'the file named: {}'.format(i3s_file))

    print('\n\nTessellating ' + path.basename(i3s_file) + ' within ' + \
            path.dirname(i3s_file) + '\n'+'~'*72+'\n')
    i2s = InS(i3s_file)
    ikle2, ipob2, meshx, meshy = tessellatePoly(i2s, debug=True)

    print('\n\nWriting down the SELAFIN file ' + \
            path.basename(out_file) + '\n'+'~'*72+'\n')
    slf = SELAFIN('')
    slf.TITLE = ''
    slf.NPLAN = 1
    slf.NDP2 = 3
    slf.NDP3 = 3
    slf.NBV1 = 1
    slf.NVAR = 1
    slf.VARINDEX = 1
    slf.VARNAMES = ['BOTTOM          ']
    slf.VARUNITS = ['M               ']
    slf.IKLE2 = ikle2
    slf.IKLE3 = slf.IKLE2
    slf.MESHX = meshx
    slf.MESHY = meshy
    slf.NPOIN2 = i2s.npoin
    slf.NPOIN3 = slf.NPOIN2
    slf.NELEM2 = len(slf.IKLE2)/slf.NDP3
    slf.NELEM3 = slf.NELEM2
    slf.IPARAM = [0, 0, 0, 0, 0, 0, 1, 0, 0, 0]
    slf.IPOB2 = ipob2
    slf.IPOB3 = slf.IPOB2
    slf.fole = {'hook':open(out_file, 'wb'), 'endian':">",
                'float':('f', 4), 'name':out_file}
    slf.tags['times'] = [1]
    if options.sph2ll != None:
        radius = 6371000.
        long0, lat0 = options.sph2ll.split(":")
        long0 = np.deg2rad(float(long0))
        lat0 = np.deg2rad(float(lat0))
        const = np.tan(lat0/2. + np.pi/4.)
        slf.MESHX = np.rad2deg(slf.MESHX/radius + long0)
        slf.MESHY = np.rad2deg(2.*np.arctan(const*np.exp(slf.MESHY/radius)) \
                                      - np.pi/2.)
    if options.ll2sph != None:
        radius = 6371000.
        long0, lat0 = options.ll2sph.split(":")
        long0 = np.deg2rad(float(long0))
        lat0 = np.deg2rad(float(lat0))
        slf.MESHX = radius * (np.deg2rad(slf.MESHX) - long0)
        slf.MESHY = radius * \
                  (np.log(np.tan(np.deg2rad(slf.MESHY)/2. + np.pi/4.)) \
                                      - np.log(np.tan(lat0/2. + np.pi/4.)))
    if options.ll2utm != None:
        zone = int(options.ll2utm)
        slf.MESHX, slf.MESHY, zone = utm.fromLatLong(slf.MESHX, slf.MESHY,
                                                     zone)
    if options.utm2ll != None:
        zone = int(options.utm2ll)
        slf.MESHX, slf.MESHY = utm.toLatLong(slf.MESHX, slf.MESHY, zone)
    slf.appendHeaderSLF()
    slf.appendCoreTimeSLF(0)
    slf.appendCoreVarsSLF([np.zeros(slf.NPOIN2)])
    slf.fole['hook'].close()

def calcs(options, code_name):
    """
    Doing calcs, crunh, transf
    """
    root_file = None
    if not options.parallel:
        if len(options.args) < 2:
            raise Exception('\nThe code "calcs" requires 2 file names\n')
        slf_file = options.args[0]
        out_file = options.args[1]
    else:
        if len(options.args) != 3:
            raise Exception('\nThe code "calcs" requires '
                            '2 file names and 1 root file name '
                            'for parallel inputs\n')
        slf_file = options.args[0]
        root_file = options.args[1]
        out_file = options.args[2]

    #/!\ TODO: possible use of os.path.relpath()
    # and comparison with os.getcwd()
    slf_file = path.realpath(slf_file)
    if not path.exists(slf_file):
        raise Exception('\nCould not find the file named: {}'.format(slf_file))
    print('\n\nCalculations for ' + path.basename(slf_file) + ' within ' + \
            path.dirname(slf_file) + '\n'+'~'*72+'\n')
    vrs = options.xvars
    calc_list = []
    if options.xvars != None:
        vrs = cleanQuotes(options.xvars.replace('_', ' '))
        calc_list = vrs.split(':')
    if code_name == 'calcs':
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = calcsSELAFIN(slf_file, times=times, root=root_file)
        print('   ~> Assembling the following variables together '\
                'into the file:')
        for calc in calc_list:
            if calc.upper() in "WATER DEPTH":
                print('      +> WATER DEPTH')
                slf.calcWaterDepth()
            if calc.upper() in "KINETIC ENERGY":
                print('      +> KINETIC ENERGY')
                slf.calcKineticEnergy()
    elif code_name == 'transf':
        # TODO: See why here tfrom... are float int everywhere else ?
        times = (float(options.tfrom), float(options.tstep),
                 float(options.tstop))
        slf = transfSELAFIN(slf_file, times=times, root=root_file)
        print('   ~> Computing an animation for the following variable(s):')
        for calc in calc_list:
            if calc.upper() in "WAVE SURFACE":
                print('      +> WAVE SURFACE')
                #if options.points != None:
                slf.calcFreeSurfaceFromARTEMIS()
            #if calc.upper() in "TIDE SURFACE":
            #   print( '      +> TIDE SURFACE and CURRENTS' )
            #   slf.calcFreeSurfaceFromTPXO()
    elif code_name == 'crunch':
        times = (int(options.tfrom), int(options.tstep), int(options.tstop))
        slf = crunchSELAFIN(slf_file, times=times, root=root_file)
        print('   ~> Assembling the following variables into the file:')
        for calc in calc_list:
            if calc.upper() in "SURFACE RANGE":
                print('      +> SURFACE RANGE')
                slf.calcSurfaceRange()
            if calc.upper() in "MAXIMUM SPEED":
                print('      +> MAXIMUM SPEED')
                slf.calcMaximumSpeed()
            if calc.upper() in "TIME OF PEAK":
                print('      +> TIME OF PEAK')
                slf.calcPeakTimeModuloM2()
            if calc.upper() in "RESIDUAL U":
                print('      +> RESIDUAL U')
                slf.calcResidualVelocity()

    slf.alterTIMES(mT=float(options.atm), pT=float(options.atp))
    slf.alterMESH(mX=float(options.axm), pX=float(options.axp),
                  mY=float(options.aym), pY=float(options.ayp))
    if options.azname != None:
        slf.alterVALUES(options.azname,
                        mZ=float(options.azm), pZ=float(options.azp))
    if options.eswitch:
        slf.alterEndian()
    if options.fswitch:
        slf.alterFloat()

    slf.putContent(out_file)
