
"""
Validation script for littoral
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 1
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # littoral scalar mode
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_littoral.cas')


        # littoral 4 proc
        cas = TelemacCas('t2d_littoral.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_littoral_par.cas',
                       cas=cas)

        del cas



    def _check_results(self):
        """
        Post-treatment processes
        """

        import os
        import numpy as np

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1e-2])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_littoral.slf',
                            eps=[1e-2])

        cwd = os.getcwd()
        poly_file = 'Poly_Littoral_01.i2s'
        f_poly = open(poly_file, 'r')

        working = self.get_vnv_working_dir('vnv_1')
        os.chdir(working)
        in_file  = 'alg_littoral.dat'
        f_in = open(in_file, 'r')
        lines = f_in.readlines()

# Ignore first two lines
        lines = lines[2:]

        time = []
        tag = []
        x = []
        y = []

        it = -1
        start = False
        for line in lines:
          if (line[0] == 'Z'):
            fields = line.split('=')
            number = int(fields[3].split(',')[0])
            t1 = float(fields[4])
            time.append(t1)
            it = it + 1
            start = True
          else:
            if (start):
              tag.append([])
              x.append([])
              y.append([])
              start = False
            fields = line.split()
            tag1 = int(fields[0].split(',')[0])
            x1 = float(fields[1].split(',')[0])
            y1 = float(fields[2].split(',')[0])
            tag[it].append(tag1)
            x[it].append(x1)
            y[it].append(y1)

# Check how many particles are in a rectangle
# at the end of the run

        xmin = 300.0
        xmax = 700.0
        ymin = 170.0
        ymax = 180.0

        print ('Check whether any drogues are in a rectangle')
        print ('at the end of the run.')

        count1 = 0
        num = len(tag[it])
        for i in range(num):
          xtest = x[it][i]
          ytest = y[it][i]
          if ((xtest > xmin) and (xtest < xmax) and \
              (ytest > ymin) and (ytest < ymax)):
            count1 = count1 + 1

        if (count1 == 100000):
          print ('No drogues in rectangle. Success.')
        else:
          print ('Drogues in rectangle. Failure.')
          exit()

# Check initial particles
# There should be 3191 particles in total
# 1385 in polygon 1
# 1579 in polygon 2
# 227 in polygon 3

# Read in polygons

        lines = f_poly.readlines()
        
        # Ignore first 14 lines
        lines = lines[14:]

        np1 = int(lines[0].split()[0])
        xpoly1 = []
        ypoly1 = []
        for line in lines[1:np1+1]:
          fields = line.split()
          xpoly1.append(float(fields[0]))
          ypoly1.append(float(fields[1]))

        lines = lines[np1+1:]
        np2 = int(lines[0].split()[0])
        xpoly2 = []
        ypoly2 = []
        for line in lines[1:np2+1]:
          fields = line.split()
          xpoly2.append(float(fields[0]))
          ypoly2.append(float(fields[1]))

        lines = lines[np2+1:]
        np3 = int(lines[0].split()[0])
        xpoly3 = []
        ypoly3 = []
        for line in lines[1:np3+1]:
          fields = line.split()
          xpoly3.append(float(fields[0]))
          ypoly3.append(float(fields[1]))

# Check how many particles are in each polygon
# at the start of the run

        count1 = 0
        count2 = 0
        count3 = 0
        num = len(tag[0])
        for i in range(num):
          if (np.mod(i,100)==0): print ('Count = ', i)
          xtest = x[0][i]
          ytest = y[0][i]
          check1 = inpoly(xtest,ytest,xpoly1,ypoly1)
          check2 = inpoly(xtest,ytest,xpoly2,ypoly2)
          check3 = inpoly(xtest,ytest,xpoly3,ypoly3)
          if (check1): count1 = count1 + 1
          if (check2): count2 = count2 + 1
          if (check3): count3 = count3 + 1

        print ('Polygon 1 should contains 1385 drogues. It contains = ', count1)
        print ('Polygon 2 should contains 1579 drogues. It contains = ', count2)
        print ('Polygon 3 should contains  227 drogues. It contains = ', count3)

        if (count1 == 1385 and count2 == 1579 and count3 == 227):
          print ('Correct initial drogue numbers. Success.')
        else:
          print ('Incorrect initial drogue number. Failure.')
          exit()

    def _post(self):
        """
        Post-treatment processes
        """

def inpoly(x,y,xsom,ysom):

  import sys
  import numpy as np

  eps = 1.e-9
  nsom = len(xsom)
  angle = -1.0
  for a in range(360):
    angle = angle + 1.0
    A = np.cos(angle*np.pi/180.0)
    B = np.sin(angle*np.pi/180.0)
    nsect = 0
    success = True
    for n in range(nsom):
      xdep = xsom[n]
      ydep = ysom[n]
      if (n < nsom-1):
        xarr = xsom[n+1]
        yarr = ysom[n+1]
      else:
        xarr = xsom[0]
        yarr = ysom[0]
      det = A*(ydep-yarr)-B*(xdep-xarr)
      if (abs(det) < eps):
        success = False
        break
      mu = ((xdep-x)*(ydep-yarr)-(ydep-y)*(xdep-xarr)) / det
      lambda1 = (A * (ydep-y) - B * (xdep-x)) / det
      test1 = abs(x+A*mu-xdep) < eps
      test2 = abs(y+B*mu-ydep) < eps
      test3 = abs(x+A*mu-xarr) < eps
      test4 = abs(y+B*mu-yarr) < eps
      if ((test1 and test2) or (test3 and test4)):
        success = False
        break
      if ((mu > -eps) and (lambda1 > -eps) and (lambda1 < 1.0+eps)):
        nsect = nsect + 1
    if (success):
      break
  z = np.mod(nsect,2)==1

  return z
