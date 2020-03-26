#!/usr/bin/env python3
"""
This script is used to test the usage of the ensemble objects manipulations.
"""
import os
import numpy as np
from telapy.tools.ensemble_utils import EnsFields

from copy import deepcopy
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.tri as mtri
from postel.plot2d import *


datadir = 'test_dict_data'
ens_size = 3
ens_first = 0

# Create a fields dictionary
a = EnsFields()
# Read in its contents from a pickle file
file1 = 'ens_fields_{:05d}_{:05d}.pkl'.format(ens_first, ens_first+ens_size-1)
a.read(os.path.join(datadir, file1))
# Check the contents
a.summary('Read from pickle file', shapes=True, minmax=True)
# Overwrite the contents from a compressed pickle file
ens_first = 3
file2 = 'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)
a.read(os.path.join(datadir, file2))
# Check the contents
a.summary('Re-read from bzip2 file', shapes=True, minmax=True)

var = 'H'
time = 375000 + 1800
# Select only a variable from another dict
b = a.select(var)
b.summary('Selected {} from existing dict'.format(var))

# Select only a time stamp from another dict
b = a.select(time = time)
b.summary('Selected time {} from existing dict'.format(time))

# Select a var and a time stamp from another dict
b = a.select(var, time)
b.summary('Selected {} at time {} from existing dict'.format(var, time))

del b

# Store a selection from a dict
filesel = 'ens_fields_{}_{}_{:05d}_{:05d}.bz2'.format(var, int(time), ens_first, ens_first+ens_size-1)
a.save(filesel, var, time)

# Thin a dictionary in place
a = a.select('H', 375900.)
a.summary('Thinned H at time 375900 from existing dict')
del a

# Import the selection dict straight from the file
c = EnsFields.load(filesel)
c.summary('Loaded from file containing a selection only')
del c

# Import a selection from a full dict
d = EnsFields.load(os.path.join(datadir, file1), time=time)
d.summary('Load just a selection')
del d

ens_size = 3
ens_first = 0
file1 = 'ens_fields_{:05d}_{:05d}.pkl'.format(ens_first, ens_first+ens_size-1)
a = EnsFields.load(os.path.join(datadir, file1))
c = a.select(time = 376800)

ens_first = 3
file2 = 'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)
b = EnsFields.load(os.path.join(datadir, file2))

print('check_concat tests')
print('  file1 and file2 can be concatenated',a.check_concat(b))
print('  file1 and itself can be concatenated',a.check_concat(a))
print('  file1 and a selection of it can be concatenated',a.check_concat(c))
print('')
del b
del c

print('check_merge tests')
print('  file1 and itself can be merged',a.check_merge(a))
print('  disjoint var selections can be merged',
      a.select('H').check_merge(a.select('Z')))
print('  disjoint time selections can be merged',
      a.select(time=375900).check_merge(a.select(time=376800)))
print('  disjoint vartime selections can be merged',
      a.select('H',time=375900).check_merge(a.select('Z',time=376800)))
print('')

# MERGING
print('Merging tests\n')

b = a.select('H')
b.summary('Selected only H')
b.merge(a,'Z')
b.summary('Merged Z back in')
del b

b = a.select('H', 375900.)
b.summary('Selected only H at 375900')
b.merge_from(filesel)
b.summary('Merged H at 376800 in from selected file')
del b

b = a.select('H', 375900.)
c = EnsFields.load(filesel)
b.update(c)
b.summary('Updated H at 376800 in from selected file')
del b
del c

b = a.select('H', 375900.)
b.merge_from(os.path.join(datadir, file1),'Z', 376800.)
b.summary('Merged Z at 376800 in from full file')
del b
del a

# CONCATENATING
print('Concatenation tests\n')

ens_size = 3
ens_first = 0
file1 = 'ens_fields_{:05d}_{:05d}.pkl'.format(ens_first, ens_first+ens_size-1)
a = EnsFields.load(os.path.join(datadir, file1))

ens_first = 3
file2 = 'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)
b = EnsFields.load(os.path.join(datadir, file2))

ens_first = 6
file3 = 'ens_fields_{:05d}_{:05d}.bz2'.format(ens_first, ens_first+ens_size-1)
c = EnsFields.load(os.path.join(datadir, file3))

a.summary('Three members 0-2')
c.summary('Three members 6-8')
print('dict 0-2 and 6-8 can be concatenated',a.check_concat(c))
a.concatenate(c)
a.summary('After concatenating 6-8')

b.summary('Three members 3-5')
print('dict 3-5 and 0-2+6-8 can be concatenated',b.check_concat(a))
b.concatenate(a)
b.summary('After concatenating 0-2+6-8')

b = EnsFields.load(os.path.join(datadir, file2))
b.concatenate(a, sort=True)
b.summary('After concatenating 0-2+6-8 with sorting')

del a, b


a = EnsFields.load(os.path.join(datadir, file1), time = 376800)
a.summary('Small file from selection')
c.summary('Larger dict from '+file3)
a.concatenate(c, time = 376800)
a.summary('after selective concatenations')

# Information access
a = EnsFields.load(os.path.join(datadir, file1))
print('Variables in {}:'.format(file1), a.var_list())
for v in a.var_list():
    print('Times for var {}:'.format(v), a.times_list(v))
if a.mapper_descr() is not None:
    print('Mapper in {}: {}'.format(file1, a.mapper_descr()))
if a.members_list() is not None:
    print('Members in {}:'.format(file1), a.members_list())
    print('Perturbation for member 1:',a.get_perturbation(1))

# Example of plotting
a = EnsFields.load(os.path.join(datadir, file1))
v = 'H'
t = 376800
p = 1
ens_size = len(a['Properties']['Members'])
field = a[v][t]['Ensemble'][p,:]
t2d_mtri = mtri.Triangulation(a['Properties']['Mesh x'],
                              a['Properties']['Mesh y'],
                              a['Properties']['Mesh tri'])

fig, ax = plt.subplots(1,1,figsize=(8,5.8),dpi=300)
cmap_name='winter'
data_name = 'water deph (m) member {}/{} t {}'.\
            format(p,ens_size,t)
plot2d_scalar_map(fig, ax, t2d_mtri, field,
                  shading='gouraud', cmap_name=cmap_name,
                  data_name=data_name)
filename = 'water_level_{}_{}'.format(v,p)
filename = '{}_{:07d}.pdf'.format(filename,int(t))
print('\nPlotting to {}'.format(filename))
ax.set_xlabel('X (m)')
ax.set_ylabel('Y (m)')
fig.savefig(filename, bbox_inches='tight')
plt.close(fig)

print('\nMy work is done\n')
