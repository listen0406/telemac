#!/usr/bin/env python3
import os
from telapy.tools.ensemble_utils import EnsObs

import matplotlib

matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.tri as mtri
from postel.plot2d import *

#run_type = 'true'
#run_type = 'bkg_ens'
run_type = 'ana'

t = 39600

create_geojson = False

datadir = {'true':'res_study_true',
           'bkg_ens':'res_study_ens',
           'ana':'res_study_ana'}
fname = {'true':'synthetic_obs.pkl',
         'bkg_ens':'ens_obs_00000_00009.pkl',
         'ana':'analysis_obs.pkl'}
field = {'true':'val',
         'bkg_ens':'Hx mean',
         'ana':'Hx'}
adj =  {'true':'observed',
         'bkg_ens':'forecasted',
         'ana':'analysed'}

a=EnsObs.load(os.path.join(datadir[run_type], fname[run_type]))
t2d_mtri = mtri.Triangulation(a['Properties']['Mesh x'],
                              a['Properties']['Mesh y'],
                              a['Properties']['Mesh tri'])

v = 'Z'
if v in a:
    if t in a[v]:
        lon = [pt[0] for pt in a[v][t]['pos']]
        lat = [pt[1] for pt in a[v][t]['pos']]
        obs = a[v][t][field[run_type]]
        vmin = np.amin(a[v][t][field[run_type]])
        vmax = np.amax(a[v][t][field[run_type]])
        
        fig, ax = plt.subplots(1, 1, figsize=(8, 5.8), dpi=144)
        cmap_name = 'winter'
        data_name = '{} water surf elev (m) t {}'. format(adj[run_type],t)
        fcol=['yellow','blue','red','green','magenta','cyan']
        plot2d_triangle_mesh(ax, t2d_mtri, color='k', linewidth=0.01)
        pickany = 1 if len(a[v][t]['pos'])<=8 else int(len(a[v][t]['pos'])/8)+1
        for i,pt in enumerate(a[v][t]['pos']):
            if not a[v][t]['loc'][i] or i%pickany == 0:
                delta = 1000. if pt[0] < 430000 else 430000-pt[0]
                ax.annotate(a[v][t]['id'][i],pt,(pt[0]+delta,pt[1]+1000.),
                            arrowprops={'arrowstyle':'->'},
                            fontsize=6)
        if len(a[v][t]['pos'])<=80:
            for i in range(len(a[v][t]['pos'])):
                if a[v][t]['loc'][i]:
                    locx = [pt[0] for pt in a[v][t]['loc'][i]]
                    locy = [pt[1] for pt in a[v][t]['loc'][i]]
                    ax.scatter(locx, locy, s=0.005, alpha=0.1, facecolor=fcol[i%6])
        img = ax.scatter(lon, lat, c=obs, cmap='jet', vmin=vmin, vmax=vmax)
        cbar = fig.colorbar(img)
        cbar.set_label(data_name)
        filename = '{}_obs_{}'.format(run_type,v)
        filename = '{}_{:07d}.png'.format(filename, int(t))
        print('\nPlotting to {}'.format(filename))
        ax.set_xlabel('X (m)')
        ax.set_ylabel('Y (m)')
        fig.savefig(filename, bbox_inches='tight')
        plt.close(fig)

v = 'H'
if v in a:
    if t in a[v]:
        lon = [pt[0] for pt in a[v][t]['pos']]
        lat = [pt[1] for pt in a[v][t]['pos']]
        obs = a[v][t][field[run_type]]
        vmin = np.amin(a[v][t][field[run_type]])
        vmax = np.amax(a[v][t][field[run_type]])
        
        fig, ax = plt.subplots(1, 1, figsize=(8, 5.8), dpi=144)
        cmap_name = 'winter'
        data_name = '{} water height (m) t {}'. format(adj[run_type],t)
        plot2d_triangle_mesh(ax, t2d_mtri, color='k', linewidth=0.01)
        for i,pt in enumerate(a[v][t]['pos']):
            deltah = 1000. if pt[0] < 430000 else 430000-pt[0]
            deltav = -1000. if (a[v][t]['id'][i] == 'La Reole' or a[v][t]['id'][i] == 'Marmande Vigicrue') else 1000.
            ax.annotate(a[v][t]['id'][i],pt,(pt[0]+deltah,pt[1]+deltav),
                        arrowprops={'arrowstyle':'->'},
                        fontsize=6)
        img = ax.scatter(lon, lat, c=obs, cmap='jet', vmin=vmin, vmax=vmax)
        cbar = fig.colorbar(img)
        cbar.set_label(data_name)
        filename = '{}_obs_{}'.format(run_type,v)
        filename = '{}_{:07d}.png'.format(filename, int(t))
        print('\nPlotting to {}'.format(filename))
        ax.set_xlabel('X (m)')
        ax.set_ylabel('Y (m)')
        fig.savefig(filename, bbox_inches='tight')
        plt.close(fig)

if create_geojson:
    fnam, pkl = os.path.splitext(fname[run_type])
    geojson_file = os.path.join(datadir[run_type],fnam+'.geojson')
    a.export(geojson_file)
