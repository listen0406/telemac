# LIBRARIES
from os import chdir, environ, path
from data_manip.extraction.telemac_file import TelemacFile
import numpy as np

import matplotlib.pyplot as plt
from postel.plot2d import *
import matplotlib.gridspec as gridspec
from matplotlib import patches

def Ws_ShieldCr(d50, rho_s = 2650.):
    '''
    Computation of critical Shields number and settling velocity depending on diameter.
    @param: d50 diameter (m)
    @param: rho_s sediment density (kg/m3)
    @return: ws settling velocity (m/s)
    @return: ShieldsCr Critical Shields Number
    @return: TauCr critical shear stress (N/m2)
    '''
    # constant
    gravity = 9.81     # gravity constant m/s2 
    Kappa = 0.4        # von Kármán constant
    nu    = 1.E-6      # kinematic viscosity m2/s 
    rho   = 1000.      # water density kg/m3

    # dimensionless diameter
    dadim = d50*(((rho_s-rho)/rho)*gravity/nu**2)**(1/3)
    print('d50 : {0:.3g} m'.format(d50), 'dimensionless diameter : {0:.3g}'.format(dadim))
    
    # SETTLING VELOCITY
    # Soulsby sand
    # ws = 0.000001/(d50)*((10.36**2+1.049*dadim**3)**0.5-10.36) 
    # Telemac formulae
    if d50 <= 10**-4:
        ws = ((rho_s/rho)-1)*gravity*d50**2/(18*nu)
    elif d50 <= 10**-3:
        ws = 10*nu/d50*((1+0.01*((rho_s/rho)-1)*gravity*d50**3/nu**2)**0.5 -1)
    else:
        ws = 1.1*(((rho_s/rho)-1)*gravity*d50)**0.5
    
    print('Settling velocity : {0:.3f} m/s'.format(ws))
    # CRITICAL SHIELDS NUMBER
    # Telemac formulae 
    if dadim <=4:
        ShieldsCr = 0.24*dadim**(-1)
    elif dadim <=10:
        ShieldsCr = 0.14*dadim**(-0.64)
    elif dadim <=20:
        ShieldsCr = 0.04*dadim**(-0.10)
    elif dadim <=150:
        ShieldsCr = 0.013*dadim**(0.29)
    else: 
        ShieldsCr = 0.045
    
    TauCr = ((rho_s-rho)*gravity*d50) * ShieldsCr
    print('Critical Shields Number : {0:3.3f}, Tau_cr : {1:3.3f} Pa'.format(ShieldsCr,TauCr))

    # limit for suspended load and bedload such as u*=ws (R=2.5=1/kappa)
    ShieldsCrSusp = (rho*ws**2)/((rho_s-rho)*gravity*d50)
    print('Shields as u*=ws : {0:3.3f}, Tau_sus : {1:3.3f} Pa'.format(ShieldsCrSusp,rho*ws**2))
    
    return ws, ShieldsCr, TauCr, ShieldsCrSusp

gravity      = 9.81              # gravity constant m/s2
Kappa        = 0.4               # von Kármán constant
rho, rho_s   = 1000., 2650.      # density kg/m3: water, sediments
# TEST3 YEN
t2d_file = path.join(environ['HOMETEL'], 
                          'notebooks', 
                          'data', 
                          'r2d_yen-exp.slf')

cli_file  = path.join(environ['HOMETEL'], 
                          'notebooks', 
                          'data', 
                          'geo_yen-exp.cli')

# Sediment size
d50, classe = 0.001, 'sand'
ks = 3.5E-3 # roughness height (m) (Nikuradse law)

# minimum acceptable value of water depth
H_clip = 0.01

# Critical value computation
ws, THETACr, TAUCr, THETACrSusp = Ws_ShieldCr(d50)

# Reading TELEMAC file
res = TelemacFile(t2d_file, bnd_file=cli_file)
print(res.varnames)

timeframe = -1

# Result extraction (choose variable depending on availability)
H     = res.get_data_value('WATER DEPTH', timeframe)
SL    = res.get_data_value("FREE SURFACE", timeframe)
#UV    = res.get_data_value('SCALAR VELOCITY', timeframe)
U    = res.get_data_value('VELOCITY U', timeframe)
V    = res.get_data_value('VELOCITY V', timeframe)
UV   = (U**2+V**2)**0.5

USTAR = res.get_data_value("FRICTION VEL.", timeframe)
TAU   = rho * USTAR**2

# clipping
ZEROS   = np.zeros(np.shape(H))
epsilon = 1.E-10 #1.E-6

#or if ks, Nikuradse height known instead of "FRICTION VEL."
#TAU   = np.abs(rho * (Kappa/(np.log(12*np.maximum(H,ZEROS+epsilon)/ks)) )**2 * UV**2)
#USTAR = np.sqrt(TAU/rho) # or if calculation of TAU instead of "FRICTION VEL."

# Shear stress with skin friction correction
TAU_peau = np.maximum((rho * (Kappa/(np.log(12*(np.maximum(H,ZEROS+epsilon)/(3*d50)))) )**2 * UV**2),ZEROS)
#TAU_peau[~np.isfinite(TAU_peau)] = 0. # without clipping of H, replace inf by 0: no water no stress

# Shields number
THETA    = TAU_peau / ((rho_s-rho)*gravity*d50)

# Rouse number
ROUSE = ws / (Kappa*np.maximum(USTAR,ZEROS+epsilon))
ROUSE = np.minimum(ROUSE,ZEROS+4) # clip to 4 as it is done in FORTRAN files

print('Time: ',res.times[timeframe],'s')
print('Rouse: [',ROUSE.min(),ROUSE.max(),']')
print('Shields: [',THETA.min(),THETA.max(),']')

# Figure: Shields and Rouse numbers
fig = plt.figure(figsize=(5,10))
gs  = gridspec.GridSpec(2, 2, width_ratios=[1, 0.05])
# Shields (with skin friction correction) ------------------------------------------------------------
ax   = fig.add_subplot(gs[0])
cbax = fig.add_subplot(gs[1])
ax.axis('equal')

res.tri.set_mask(None) # pas de masque des bancs

plot2d_triangle_mesh(ax, res.tri,  x_label='X (m)', y_label='Y (m)', color='k', 
             linewidth=0.05)
mask = mask_triangles(res.tri, H, threshold=H_clip)
res.tri.set_mask(mask)

plot2d_scalar_map(fig, ax, res.tri, THETA, data_name="Shields number\n with skin friction correction\n d50: {0:.0f} µm".format(d50*1.E6),
                  cmap_name='Spectral_r',cbar_cax=cbax,
                  vmin=0,vmax=4,cbar_properties={'extend':"max"})

plot2d_scalar_contour(fig, ax, res.tri, THETA, colorbar=False,linewidths=0.5,
                  levels=[0,THETACr], colors="k", x_label='', y_label='')

cs = ax.tricontourf(res.tri, THETA, [0,THETACr],
                    hatches=["..."], colors=None,cmap="Greys") #"\\\\"
for i, collection in enumerate(cs.collections):
    collection.set_edgecolor('k')
    collection.set_facecolor('none')
p = patches.Rectangle((0,0), 1, THETACr, linewidth=1, fill=None, hatch='...',color='k')
cbax.add_patch(p)
cbax.annotate(r'$\Theta_c$',xy=(1,THETACr))
cbax.plot(0.5,THETACrSusp,'ok')
cbax.annotate(r'u*=w$_s$',xy=(1,THETACrSusp))
ax.set_xlabel('X (m)')
ax.set_ylabel('Y (m)')

# Rouse -------------------------------------------------------------------------------------------
ax1  = ax
ax   = fig.add_subplot(gs[2])
cbax = fig.add_subplot(gs[3])
ax.axis('equal')

res.tri.set_mask(None) # pas de masque des bancs
plot2d_triangle_mesh(ax, res.tri,  x_label='X (m)', y_label='Y (m)', color='k', 
             linewidth=0.05) 
mask = mask_triangles(res.tri, H, threshold=H_clip)
res.tri.set_mask(mask)

plot2d_scalar_map(fig, ax, res.tri, ROUSE, data_name="Rouse number\n d50: {0:.0f} µm".format(d50*1.E6),
           cmap_name='Spectral',cbar_cax=cbax,
           vmin=0,vmax=3,cbar_properties={'extend':"max"})#,

plot2d_scalar_contour(fig, ax, res.tri, ROUSE, colorbar=False,linewidths=0.5,
                  levels=[0,0.8,1.2], colors="k", x_label='', y_label='')
cs = ax.tricontourf(res.tri, ROUSE, [0,0.8,1.2,2.5,1.E6],
                    hatches=["..","//",'.',"\\\\\\"], colors=None,cmap="Greys") #"\\\\"

for i, collection in enumerate(cs.collections):
    collection.set_edgecolor('k')
    collection.set_facecolor('none')

p = patches.Rectangle((0,0), 1, 0.8, linewidth=1, fill=None, hatch='..',color='k')
cbax.add_patch(p)
p = patches.Rectangle((0,0.8), 1, 1.2-0.8, linewidth=1, fill=None, hatch='//',color='k')
cbax.add_patch(p)
p = patches.Rectangle((0,1.2), 1, 2.5-1.2, linewidth=1, fill=None, hatch='.',color='k')
cbax.add_patch(p)
p = patches.Rectangle((0,2.5), 1, 1.E6, linewidth=1, fill=None, hatch='\\\\\\',color='k')
cbax.add_patch(p)
cbax.annotate('WL',xy=(1,0+0.01))
cbax.annotate('SL',xy=(1,0.8))
cbax.annotate('SL\n+BL',xy=(1,1.2+0.01))
cbax.annotate('BL',xy=(1,2.5+0.01))

ax.set_xlabel('X (m)')
ax.set_ylabel('Y (m)')
