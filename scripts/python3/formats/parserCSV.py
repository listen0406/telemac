#!/usr/bin/env python
r"""@author TELEMAC-MASCARET Consortium

    @brief Tools for handling ASCII data files (such as CSV) in python.
"""
from __future__ import print_function
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import re
from os import path, remove
import numpy as np

# _____                   __________________________________________
# ____/ Global Variables /_________________________________________/
#

# _____                  ___________________________________________
# ____/ General Toolbox /__________________________________________/
#
# same as in parserFortran
def cleanSpaces(istr):
    istr = istr.strip()
    while '  ' in istr:
        istr = istr.replace('  ', ' ')
    while ' ,' in istr:
        istr = istr.replace(' ,', ',')
    while ', ' in istr:
        istr = istr.replace(', ', ',')
    return istr

# _____                  ___________________________________________
# ____/ Primary Classes /__________________________________________/
#
VAR_BRACKS = re.compile(r'(?P<name>.*?)(?P<unit>\([\w,*\s+-/:]*?\))')
CSV_HEADER = re.compile(r'[#]')

class CSV(object):

    def __init__(self, fileName=''):
        """
        Initialise the CSV class

        @param fileName (string) If given data is read from it
        """
        self.rowheader = []
        self.rowvars = []
        self.rowunits = []
        self.colvars = ''
        self.colunits = ''
        self.colcore = None
        if fileName != '':
            self.getFileContent(fileName)

    def getColumns(self, vrs):
        """
        Returns the values for columns having the name contained in vrs

        @param vrs (string) list of variables (name:type) to output ; separated

        @returns ???
        """
        # ~~> identify column subset
        subset = []
        colvar = self.colvars+' '+self.colunits
        rowvar = []
        out_var = vrs.split(';')
        for var in out_var:
            var_name = var.split(':')[0]
            for i in range(len(self.rowvars)):
                if var_name.lower() in self.rowvars[i].lower():
                    subset.append(i+1)
                    rowvar.append(self.rowvars[i]+' '+self.rowunits[i])
        return (colvar, self.colcore[0]), [('', rowvar, self.colcore[subset])]

    def addColumns(self, x, ys):
        """
        Add a new columns to the csv file

        @param x columns ???
        @param ys data ???
        """
        if self.colcore == None:
            xunit = '(-)'
            xname, x0 = x
            proc = re.match(VAR_BRACKS, xname)
            if proc:
                xname = proc.group('name').strip()
                xunit = proc.group('unit').strip()
            self.colvars = xname
            self.colunits = xunit
            self.colcore = np.array([x0])
        elif len(x[1]) != len(self.colcore[0]):
            raise Exception(\
                    '... cannot aggregate columns of different supports: '
                    '{}'.format(repr(x[0])))
        u0 = '(-)'
        ynames, y0 = ys
        dim = len(ynames) - 1
        # ynames[0] is an extra meta data
        if dim == 1: # /!\ This has been checked
            # ~~> This is called for cast objects, for intance
            n0 = ynames[1]
            for i0 in range(len(n0)): # each variables
                proc = re.match(VAR_BRACKS, n0[i0])
                if proc:
                    n0[i0] = proc.group('name').strip()
                    u0 = proc.group('unit').strip()
                self.rowvars.append(n0[i0])
                self.rowunits.append(u0)
                self.colcore = np.vstack((self.colcore, y0[i0]))
        elif dim == 2:
            # ~~> This is called for 1d:history, for instance
            n0, n1 = ynames[1:]
            for i1 in range(len(n1)):
                for i0 in range(len(n0)):
                    proc = re.match(VAR_BRACKS, n0[i0])
                    if proc:
                        n0[i0] = proc.group('name').strip()
                        u0 = proc.group('unit').strip()
                    self.rowvars.append(n0[i0]+':'+str(n1[i1]))
                    self.rowunits.append(u0)
                    self.colcore = np.vstack((self.colcore, y0[i0][i1]))
        elif dim == 3:       # /!\ This has been checked
            # ~~> This is called for 1d:v-section, for instance
            n0, n1, n2 = ynames[1:]
            for i2 in range(len(n2)):       # each plan
                for i1 in range(len(n1)):    # each time
                    for i0 in range(len(n0)): # each variables
                        self.rowvars.append(n0[i0]+':'+str(n1[i1])+'_'+\
                                            str(n2[i2]))
                        self.rowunits.append(u0)
                        self.colcore = np.vstack((self.colcore, y0[i0][i1][i2]))
        elif dim == 4:
            n0, n1, n2, n3 = ynames[1:]
            for i3 in range(len(n3)):
                for i2 in range(len(n2)):
                    for i1 in range(len(n1)):
                        for i0 in range(len(n0)):
                            self.rowvars.append(n0[i0]+':'+str(n1[i1])+\
                                                '_'+str(n2[i2])+'_'+str(n3[i3]))
                            self.rowunits.append(u0)
                            self.colcore = np.vstack((self.colcore,
                                                      y0[i0][i1][i2][i3]))

    def putFileContent(self, fileName):
        """
        Write content of class into a file.

        @param fileName Name of the file that will contain the data
        """
        if path.exists(fileName):
            remove(fileName)
        with open(fileName, 'wb') as fle:
            if len(self.rowheader) > 0:
                fle.write('\n'.join(self.rowheader)+'\n')
            else:
                fle.write(b'#\n#\n') # TODO: use header for meta data
            fle.write('{},{}\n'.format(self.colvars, ','.join(self.rowvars))\
                      .encode('utf-8'))
            fle.write('{},{}\n'.format(self.colunits, ','.join(self.rowunits))\
                      .encode('utf-8'))
            np.savetxt(fle, self.colcore.T, delimiter=',')

    def getFileContent(self, fileName):
        """
        Read data from an ascii file

        @param fileName (string) Name of the input file
        """
        if not path.exists(fileName):
            raise Exception('... could not find your ASCII file: '
                            '{}'.format(fileName))
        with open(fileName, 'r', encoding='utf-8') as fle:
            # ~~> parse header
            is_head = True
            while is_head:
                line = fle.readline()
                if line[0] == '#':
                    self.rowheader.append(line.rstrip())
                else:
                    is_head = False
            # ~~> parsing character
            # TODO: add delimiter as argument
            self.char = ','
            if self.char not in line.rstrip():
                self.char = ' '

            # ~~> column header - variables
            vrs = cleanSpaces(line).split(self.char)
            self.colvars = vrs[0]
            self.rowvars = vrs[1:]
            # ~~> column header - unit
            line = fle.readline()
            units = cleanSpaces(line).split(self.char)
            self.colunits = units[0]
            self.rowunits = units[1:]
            if len(self.rowvars) != len(self.rowunits):
                raise Exception('... variables and units are incorrectly '
                                'numbered in {}'.format(fileName))
            # ~~> parse main values
            data = np.loadtxt(fle, comments='#', delimiter=self.char)
            self.colcore = data.T
