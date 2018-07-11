r"""@author Sebastien E. Bourban

    @note ... this work is based on a collaborative effort between
  .________.                                                          ,--.
  |        |                                                      .  (  (
  |,-.    /   HR Wallingford                EDF - LNHE           / \_ \_/ .--.
  /   \  /    Howbery Park,                 6, quai Watier       \   )   /_   )
    ,.  `'     Wallingford, Oxfordshire      78401 Cedex           `-'_  __ `--
  /  \   /    OX10 8BA, United Kingdom      Chatou, France        __/ \ \ `.
 /    `-'|    www.hrwallingford.com         innovation.edf.com   |    )  )  )
!________!                                                        `--'   `--

    @history 15/11/2011 -- Sebastien E. Bourban

    @history 25/08/2013 -- Sebastien E. Bourban and Juliette C. Parisi
        Complete re-work of the definition of points and frames:
        - points can include 3D points with vairous vertical references to planes
        - frames can include ranges
        These are mainly used to parse the keys "extract" and "time" set in the
            XML files for the validation or the extraction of data.

    @history 23/09/2014 -- Sebastien E. Bourban
        parseArrayGrid has been split to include both 2D and 3D grids

    @brief
            Various method to parse strings into values, arrays, etc.
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import re
import sys
from math import gcd

# _____                  ___________________________________________
# ____/ General Toolbox /__________________________________________/
#

RNG2D = re.compile(r'(?P<n>[\d:+-]+)', re.I)
NOD2D = re.compile(r'(?P<n>\d+)', re.I)
PNT2D = re.compile(r'\((?P<n>[^\(\)]+?)\)', re.I)
SPL2D = re.compile(r'\{(?P<n>[^\(\)]+?)\}', re.I)

EMPTY = re.compile(r'[\(\[][\)\]]', re.I)
#PLANS = re.compile(r'\[(?P<n>[\d;,]+?)\]', re.I)
NUMBR = re.compile(r'(?P<n>[\d.+-dDeE]+?)')

SIMPLE = re.compile(r'(?P<n>([\d:+-]+|\([\d.+-dDeE]+?\)))')
COMPLX = re.compile(\
        r"""(?P<n>(\d+|\{[\d.+-dDeE]+?[;,][\d.+-dDeE]+?\}|\([\d.+-dDeE]+?[;,]
        [\d.+-dDeE]+?\)|[\[\(][\]\)])((?=[^#@])|[#@][\[\(].+?[\]\)]|
        [#@][^,;\[\(\)\]]+))""", re.I)

#SQUOTE = re.compile(r"(?P<squot>'.*?')") #,re.I)
#DQUOTE = re.compile(r'(?P<dquot>".*?")') #,re.I)

# _____                       ______________________________________
# ____/ General Time Jumping /_____________________________________/
#

def parseArrayFrame(s, size=-1):
    """
    @brief     Decoding structure all in order
        The list of frames is delimiting points either by ',' or ';',
            and the ranges by ':'
        The output is an arry [..]. Each term is either:
            (a) an integer, representing a frame or a node or a plane for instance
            (b) a 1D-tuple of a real value, representing a time or a depth
            (c) a 3D-tuple of integers, representing an array range [0;-1;1] by
                 default
    @examples of input / output
        '5'         =>  [5]
        '[4]'       =>  [4]
        '[5,6,7,0]' =>  [5, 6, 7, 0]
        '(5.6)'     =>  [(5.6,)]
        '(76);(4),[(3.3);4:14:2;0:6;8]'
                        =>  [(76.0,), (4.0,), (3.3,), (4, 14, 2), (0, 6, 1), 8]
    """
    frames = []

    # ~~ Special deal of all times ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if s == '[]':
        if size >= 0:
            return [range(size)]
        else:
            return [[0, -1, 1]]

    # ~~ Identify individual frames ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for node in re.findall(SIMPLE, s+','):

        # ~~> Is it a time (t) or a frame / range
        t = node[1]
        proci = re.match(RNG2D, t)
        procr = re.match(PNT2D, t)
        if proci:
            rt = proci.group('n').split(':')
            if len(rt) == 1:
                frame_a = [int(rt[0])]
                if size >= 0:
                    if frame_a[0] < 0:
                        frame_a[0] = max(0, size + frame_a[0])
                    else:
                        frame_a[0] = min(frame_a[0], size-1)
                    frame_a = range(frame_a[0], frame_a[0]+1, 1)
            else:
                if len(rt) == 2:
                    frame_a = [int(rt[0]), int(rt[1]), 1]
                if len(rt) == 3:
                    frame_a = [int(rt[0]), int(rt[1]), int(rt[2])]
                if size >= 0:
                    if frame_a[0] < 0:
                        frame_a[0] = max(0, size + frame_a[0])
                    else:
                        frame_a[0] = min(frame_a[0], size-1)
                    if frame_a[1] < 0:
                        frame_a[1] = max(0, size + frame_a[1])
                    else:
                        frame_a[1] = min(frame_a[1], size-1)
                    frame_a = range(frame_a[0], frame_a[1]+1, frame_a[2])
        elif procr:
            frame_a = (float(procr.group('n')),)
        else:
            raise Exception('... could not parse the point <{}> from the string "{}"'.format(node[0],s)) 

        # ~~> Final packing
        frames.extend(frame_a)

    return frames

# _____                        _____________________________________
# ____/ General Space Jumping /____________________________________/
#

def parseArrayPoint(s, size=-1):
    """
    @brief     Decoding structure all in order
        The list of frames is delimiting points either by ',' or ';',
            and the ranges by ':'
        The output is an arry [..]. Each term is complicated ...
    @examples of input / output
        # either a 2D node value or a vertical 1D profile covering all planes
        # above the 2D node
        '5'  =>  [(5, [(0, -1, 1)])]
        '(5)' =>  [(5, [(0, -1, 1)])]
        '9@2,58#3,18,4#1,4#1,76@0.e-3,8@0.5'
            =>  [(9, ([2.0, -1],)),
                  (58, [3]),
                  (18, [(0, -1, 1)]),
                  (4, [1]),
                  (4, [1]),
                  (76, ([0.0, -1],)),
                  (8, ([0.5, -1],))]
        '(4,5,6),[]#900'
            =>  [((4.0, 5.0, 6.0), [(0, -1, 1)]),
                  ([], [900])]
        '(3;4,5)#[]'
            =>  [(3, [(0, -1, 1)]),
                  (4, [(0, -1, 1)]),
                  (5, [(0, -1, 1)])
        '(4;5,6)#[5:4;6;0:-1:2]'
            =>  [((4.0, 5.0, 6.0), [(5, 4, 1), 6, (0, -1, 2)])]
        '9@2,58#3,18,(4;7)#1,4#1,(76;4)@1.e-1,[8@(0.5;0.7)'
            =>  [(9, ([2.0, -1],)),
                  (58, [3]),
                  (18, [(0, -1, 1)]),
                  ((4.0, 7.0), [1]),
                  (4, [1]),
                  ((76.0, 4.0), ([0.1, -1],)),
                  (8, ([0.5, -1],[0.7, -1]))]
        '(4;5,6)#[5;6]'
            =>  [((4.0, 5.0, 6.0), [5, 6])]
        '(4;5,6)@(-5#3;6)'
            =>  [((4.0, 5.0, 6.0), ([-5.0, 3], [6.0, -1]))]
    """

    points = []

    # ~~ Special deal of all points ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if s == '':
        if size >= 0:
            return [([], range(size))]
        else:
            return [([], [0])]

    # ~~ Identify individual points ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for node in re.findall(COMPLX, s+','):

        # ~~> Is it a point (x,y) or a node n
        xy = node[1]
        proci = re.match(NOD2D, xy)
        procs = re.match(SPL2D, xy)
        procr = re.match(PNT2D, xy)
        proce = re.match(EMPTY, xy)
        if proci:
            point_a = int(proci.group('n'))
        elif procr:
            xy = procr.group('n').replace(',', ';').split(';')
            if len(xy) == 2:
                point_a = (float(xy[0]), float(xy[1]))
            if len(xy) != 2:
                raise Exception('... we are not allowing anything anything but a pair (x,y).'\
                        ' You have: <{}> from the string "{}"\n'
                        '   +> if you need (x,y,z) you should use a depth ' 
                                'above plan 0: (x,y)@z#0'.format(node[0],s))
        elif proce:
            point_a = []
        elif procs:
            xy = procs.group('n').replace(',', ';').split(';')
            if len(xy) == 2:
                point_a = (int(xy[0]), int(xy[1]))
            elif len(xy) == 3:
                point_a = (int(xy[0]), int(xy[1]), int(xy[2]))
            else:
                raise Exception('... could not parse the number of re-sampling steps. '
                        'You have: <{}>from the string "{}"'.format(node[0],s)) 
            points.append(point_a)
            continue
        else:
            raise Exception('... could not parse the point <{}>'
                            'from the string "{}"'.format(node[0],s))

        # ~~> Is it a depth d or a plane p or both
        point_b = []
        if node[2] != '':
            tp = node[2][0]
            zp = node[2][1:]
            if tp == '#':      # this is a plane or a series of planes
                proci = re.match(RNG2D, zp)
                if proci:
                    zp = '['+zp+']'
                point_b = parseArrayFrame(zp, size)
            # this is a depth or a series of depth, referenced by planes
            if tp == '@':
                procr = re.match(NUMBR, zp)
                if procr:
                    zp = '('+zp+')'
                    procp = re.match(PNT2D, zp)
                if procp:
                    point_b = []
                    for p in procp.group('n').replace(',', ';').split(';'):
                        if '#' in p:
                            a, b = p.split('#')
                            point_b.append([float(a), int(b)])
                        else:
                            # from the surface plane by default
                            point_b.append([float(p), -1])
                    point_b = tuple(point_b)
        else:
            if size >= 0:
                point_b = range(size)
            else:
                point_b = [0, -1, 1]

        # ~~> Final packing
        points.append((point_a, point_b))

    return points

def parseArrayGrid(s, size):
    """
    @brief     Decoding structure all in order
        The grid is defined by two points and an array of re-sampling steps
        The input 'size' is either:
            - in 2D a pair of 2D points ( bottom-left, top-right )
            - in 3D a pair of 2D points and a range of planes
        The input 'size' is a pair of complex points (2D or 3D) and
            a set of re-sampling numbers
        The output is an arry [..]. Each term is complicated ...
    """

    grids = []
    minz = 0.
    maxz = 0.
    minp = 0
    maxp = 0

    if len(size) == 3:
        (minx, miny), (maxx, maxy), (minp, maxp) = size
    elif len(size) == 2:
        if len(size[0]) == 2:
            (minx, miny), (maxx, maxy) = size
        else:
            (minx, miny, minz), (maxx, maxy, maxz) = size
    nz = maxp - minp

    # ~~ Special deal of all points ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if s == '[]':
        dist = (maxy-miny+maxx-minx)/20.0  # arbitrary value of 20 points
        dist = min(dist, maxx-minx)
        dist = min(dist, maxy-miny)
        xo = (maxx+minx)/2.0
        yo = (maxy+miny)/2.0
        nx = max(2, int((maxx-minx)/dist))
        ny = max(2, int((maxy-miny)/dist))
        dist = min(dist, (maxx-minx)/(1.0*nx))
        dist = min(dist, (maxy-miny)/(1.0*ny))
        if len(size) == 2 and len(size[0]) == 2:
            return [[(xo-nx*dist/2.0, yo-ny*dist/2.0),
                     (xo+nx*dist/2.0, yo+ny*dist/2.0),
                     [nx, ny]]]
        #TODO: make sure you can suport this option
        elif len(size) == 2 and len(size[0]) == 3:
            zo = (maxz+minz)/2.0
            nz = 10
            dizt = (maxx-minx)/(1.0*nz)  # arbitrary value of 10 points
            return [[(xo-nx*dist/2.0, yo-ny*dist/2.0, zo-nz*dizt/2.0),
                     (xo+nx*dist/2.0, yo+ny*dist/2.0, zo+nz*dizt/2.0),
                     [nx, ny, nz]]]
        else:
            return [[(xo-nx*dist/2.0, yo-ny*dist/2.0),
                     (xo+nx*dist/2.0, yo+ny*dist/2.0),
                     range(minp, maxp), [nx, ny, nz]]]

    # ~~ Decoding of user entrance ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    s2g = parseArrayPoint(s)
    if gcd(len(s2g), 3) != 3:
        raise Exception('... could not parse your grid . "{}' 
                '". It should be triplets made of 2 points (;)(;) '
                'and an array of resampling steps {;}.'.format(s))
    for i in range(len(s2g)/3):
        pta, ptb, np = s2g[3*i:3*(i+1)]
        if len(np) == 2:
            grids.append([pta[0], ptb[0], np])
        #TODO: support a range of fixed depths as well as fixed planes
        elif len(np) == 3:
            zp = '['+str(pta[1][0])+':'+str(ptb[1][0])+']'
            grids.append([pta[0], ptb[0], parseArrayFrame(zp, nz), np])

    return grids

def parseArrayPaires(s):

    paires = []

    # ~~ Special deal of all paires ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if s == '':
        return []

    # ~~ Identify individual paires ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    for node in re.findall(COMPLX, s+','):

        # ~~> Is it a point (x,y) or a node n
        xy = node[1]
        proci = re.match(NOD2D, xy)
        procr = re.match(PNT2D, xy)
        proce = re.match(EMPTY, xy)
        if proci:
            point_a = int(proci.group('n'))
        elif procr:
            xy = procr.group('n').replace(',', ';').split(';')
            if len(xy) == 2:
                point_a = (float(xy[0]), float(xy[1]))
            if len(xy) != 2:
                raise Exception('... we are not allowing anything anything but a pair (x,y).'
                      ' You have: <{}>from the string "{}"\n'
                      '   +> if you need (x,y,z) you should use a depth above '
                      'plan 0: (x,y)@z#0'.format(node[0],s))

        elif proce:
            point_a = []
        else:
            raise Exception('... could not parse the point <{}>'
                            'from the string "{}"'.format(node[0],s))

        # ~~> Final packing
        paires.append(point_a)

    return paires

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban"
__date__ = "$15-Nov-2011 08:51:29$"

def main():

    # ~~ space ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if True:    # S.E.Bourban completed testing on August 25, 2013
        print('\n\n')
        strings = ['5', '9@2,58#3,18,4#1,4#1,76@0.e-3,8@0.5', '(4,5,6),[]#900',
                   '(3;4,5)#[]', '(4;5,6)#[5:4;6;0:-1:2]', '(5)',
                   '9@2,58#3,18,(4;7)#1,4#1,(76;4)@1.e-1,[8@(0.5;0.7)',
                   '(4;5,6)#[5;6]', '(4;5,6)@(-5#3;6)']
        for s in strings:
            print(s+' => '+repr(parseArrayPoint(s)))

    # ~~ time ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if True:   # S.E.Bourban completed testing on August 25, 2013
        print('\n\n')
        strings = ['5', '[4]', '[5,6,7,0]', '(5.6)',
                   '(76);(4),[(3.3);4:14:2;0:6;8]']
        for s in strings:
            print(s+' => '+repr(parseArrayFrame(s)))

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')

    sys.exit(0)

if __name__ == "__main__":
    main()
