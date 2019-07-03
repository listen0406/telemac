#!/usr/bin/python3
"""
Contains function to plot scalar and vectors in 2d
"""
from data_manip.formats.regular_grid import interpolate_on_grid
import numpy as np
import matplotlib.cm as cm
import matplotlib.tri as mtri
import matplotlib as mpl
import matplotlib.pyplot as plt

def set_frame_limits(mesh, margin=0.02):
    """
    Computes frame limits based on mesh x,y coordonates

    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param margin (float) percentage used to set frame margin (default: 0.02)
    """
    if isinstance(mesh, mtri.triangulation.Triangulation):
        x, y = mesh.x, mesh.y
    elif isinstance(mesh, tuple):
        x, y = mesh
    else:
        raise ValueError("Unknown mesh type")

    xlen = np.max(x) - np.min(x)
    ylen = np.max(y) - np.min(y)
    xlim = [np.min(x) - margin*xlen, np.max(x) + margin*xlen]
    ylim = [np.min(y) - margin*ylen, np.max(y) + margin*ylen]

    return xlim, ylim

def set_extrema(data, vmin, vmax):
    """
    Set default min and max values for display range

    @param axe (matplotlib.axe) Axe on which to apply
    @param data (np.array) Data values
    @param vmin (float) Minimal value of data given
    @param vmax (float) Maximal value of data given
    """
    if vmin is None:
        vmin = np.min(data)
    if vmax is None:
        vmax = np.max(data)
    return vmin, vmax

def mask_triangles(tri, data, threshold=0.001):
    """
    Defines a boolean mask to mask triangles
    when data on triangles is < threshold

    @param tri (matplotlib.tri.Triangulation) triangular mesh
    @param data (numpy.array) scalar data used for masking
    @param threshold (float) threshold used for masking
    """
    out = []
    for points in tri.triangles:
        i, j, k = points
        data_tri = (data[i] + data[j] + data[k])/3.
        if data_tri < threshold:
            out.append(True)
        else:
            out.append(False)
    return out

def mask_triangles_new(tri, data, relation='leq', threshold=0.001):
    """
    Defines a boolean mask to mask triangles
    when data on triangles is < threshold

    @param tri (matplotlib.tri.Triangulation) triangular mesh
    @param data (numpy.array) scalar data used for masking
    @param threshold (float) threshold used for masking
    @param relation (str) how the masking is done relatively to the threshold,
    can be 'leq' (=<), 'geq' (=>), 'neq' (!=) or 'eq' (==), (default 'leq')
    """
    out = []
    for points in tri.triangles:
        i, j, k = points
        data_tri = (data[i] + data[j] + data[k])/3.
        if relation == 'geq':
            if data_tri >= threshold:
                out.append(True)
            else:
                out.append(False)
        elif relation == 'leq':
            if data_tri <= threshold:
                out.append(True)
            else:
                out.append(False)
        elif relation == 'eq':
            if data_tri == threshold:
                out.append(True)
            else:
                out.append(False)
        elif relation == 'neq':
            if data_tri != threshold:
                out.append(True)
            else:
                out.append(False)
        else:
            raise ValueError("Unknown relation, try 'leq', 'geq' or other")
    return out

def plot2d_annotate_bnd(axe, tri, bnd_info,
                        colors=None, **kwargs):
    """
    Annotate boundary conditions

    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param tri (matplotlib.tri.Triangulation) triangular mesh
    @param colors (list) colors associated to boundary conditions
    (default plt.rcParams['axes.prop_cycle'].by_key()['color'])
    @param bnd_info (tuple) boundary conditions information (default None)
    """
    x, y = tri.x, tri.y
    nbor, liubor, lihbor, livbor, _ = bnd_info
    nbnd_poin = len(nbor)

    if colors is None:
        colors = mpl.pyplot.rcParams['axes.prop_cycle'].by_key()['color']
    label_bool = [False for i in range(len(colors))]

    bnd_types_dict = {'Closed boundaries/walls (2,2,2)': [2, 2, 2],
                      'Prescribed H (5,4,4)':            [5, 4, 4],
                      'Prescribed Q (4,5,5)':            [4, 5, 5],
                      'Prescribed Q and H (5,5,5)':      [5, 5, 5],
                      'Prescribed UV (4,6,6)':           [4, 6, 6],
                      'Prescribed UV and H (5,6,6)':     [5, 6, 6],
                      'Incident waves (1,1,1)':          [1, 1, 1],
                      'Custom (0,0,0)':                  [0, 0, 0]}
    labels = []
    handles = []
    for i in range(nbnd_poin):
        idx = 0
        bc_type = [lihbor[i], liubor[i], livbor[i]]
        colori = 'k'
        for key, item in bnd_types_dict.items():
            if bc_type == item:
                colori = colors[idx]
                if not label_bool[idx]:
                    label_bool[idx] = True
                    labels.append(key)
                    handles.append(mpl.lines.Line2D([0], [0],\
                        lw=0., marker='o', color=colori))
            idx += 1

        xi, yi = x[nbor[i]], y[nbor[i]]
        axe.plot(xi, yi, color=colori, **kwargs)

    axe.legend(handles, labels)

def plot2d_annotate_liq_bnd(axe, tri, liq_bnd_info, colors=None, **kwargs):
    """
    Annotate liquid boundaries

    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param tri (matplotlib.tri.Triangulation) triangular mesh
    @param colors (list) colors associated to boundary conditions
    (default plt.rcParams['axes.prop_cycle'].by_key()['color'])
    @param liq_bnd_info (tuple) boundary conditions information (default None)
    """
    x, y = tri.x, tri.y
    nbor, numliq = liq_bnd_info
    nbnd_poin = len(nbor)

    if colors is None:
        colors = mpl.pyplot.rcParams['axes.prop_cycle'].by_key()['color']
    label_bool = [False for i in range(len(colors))]

    nliq_bnd = np.max(numliq)

    # If we have at least one solid boundary
    if np.min(numliq) == 0:
    # Initialise labels with the solid boundary
        labels = ['Solid Boundary']
        handles = [mpl.lines.Line2D([0], [0], lw=0.,\
                        marker='o', color=colors[0])]
    else:
        labels = []
        handles = []

    # Creating labels/handles for each liquid boundary (They are number from 1)
    for i in range(1, nliq_bnd+1):
        labels.append('Liquid boundary {}'.format(i))
        handles.append(mpl.lines.Line2D([0], [0],\
                       lw=0., marker='o', color=colors[i]))

    # Plotting each boundary mapping it with its
    for i in range(nbnd_poin):
        x_i, y_i = x[nbor[i]], y[nbor[i]]
        axe.plot(x_i, y_i, color=colors[numliq[i]], **kwargs)

    axe.legend(handles, labels)

def plot2d_triangle_mesh(axe, tri, x_label='', y_label='',
                         color='k', linewidth=0.1,
                         **kwargs):
    """
    Plot a 2d representation of a triangle mesh

    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param tri (matplotlib.tri.Triangulation) triangular mesh
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param color (str) mesh color (default 'k')
    @param linewidth (float) thickness of the plots line (default 0.1)
    @param bnd_info (tuple) boundary conditions information (default None)
    @param kwargs (dict) rest of optional arguments given to triplot
    """
    axe.triplot(tri, color=color, linewidth=linewidth, **kwargs)
    xlim, ylim = set_frame_limits(tri)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_image(axe, x_label='', y_label='',
                 image=None, image_file=None, **kwargs):
    """
    Plot a 2d image

    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param image (array) image to plot (default: None)
    @param image_file (str) image file to plot (default: None)
    """
    assert image is not None or image_file is not None

    if image_file is not None:
        image = mpl.pyplot.imread(image_file)

    axe.imshow(image, **kwargs)
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_scalar_map(fig, axe, mesh, data,\
        x_label='', y_label='', data_name='data',\
        colorbar=True, vmin=None, vmax=None, nv=11,\
        shading='gouraud', cmap_name='jet', **kwargs):
    """
    Plot the 2d map of scalar data on triangulation
    (matplotlib tripcolor)

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param data (numpy.array) scalar data to plot
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param data_name (str) name of the data to display
    @param colorbar (bool) show colorbar (default: True)
    @param vmin (float) Minimal value of data to plot
    @param vmax (float) Maximal value of data to plot
    @param nv (integer) Number of sample for colorbar range (default 10)
    @param shading (str) shading used in tripcolor (default 'gouraud')
    @param cmap_name (str) colormap name (default 'jet')
    @param kwargs (dict) rest of optional arguments given to tripcolor
    """
    # Getting cmap object from name
    cmap = cm.get_cmap(name=cmap_name, lut=None)

    # Setting extrema
    vmin, vmax = set_extrema(data, vmin, vmax)
    if vmin == vmax:
        if vmin == 0:
            vmin = -0.1
            vmax = 0.1
        else:    
            vmin = 0.95*vmin
            vmax = 1.05*vmax
    v = np.linspace(vmin, vmax, nv, endpoint=True)

    # Plotting scalar color map
    if isinstance(mesh, mtri.triangulation.Triangulation):
        img = axe.tripcolor(mesh, data, shading=shading,
                            cmap=cmap, vmin=vmin, vmax=vmax,
                            **kwargs)
    elif isinstance(mesh, tuple):
        x, y = mesh
        img = axe.pcolormesh(x, y, data, shading=shading,
                             cmap=cmap, vmin=vmin, vmax=vmax,
                             **kwargs)
    else:
        raise ValueError("Unknown mesh type")

    # Adding color bar if requested
    if colorbar:
        cbar = fig.colorbar(img, ax=axe, ticks=v)
        cbar.set_label(data_name)

    # Set frame default limits
    xlim, ylim = set_frame_limits(mesh)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])

    # Adding labels
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_scalar_filled_contour(fig, axe, mesh, data,\
         x_label='', y_label='', data_name='data',\
         colorbar=True, vmin=None, vmax=None, nv=11,
         cmap_name='jet', **kwargs):
    """
    Plot a 2d filled contour of scalar data on triangulation
    (matplotlib tricontourf)

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param data (numpy.array) scalar data to plot
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param data_name (str) name of the data to display
    @param colorbar (bool) show colorbar (default: True)
    @param vmin (float) Minimal value of data to plot
    @param vmax (float) Maximal value of data to plot
    @param nv (integer) Number of sample for colorbar range (default 10)
    @param cmap_name (str) colormap name (default: 'jet')
    @param kwargs (dict) rest of optional arguments given to tricontourf
    """
    # Getting cmap object from name
    cmap = cm.get_cmap(name=cmap_name, lut=None)

    # Setting extrema
    vmin, vmax = set_extrema(data, vmin, vmax)
    if vmin == vmax:
        if vmin == 0:
            vmin = -0.1
            vmax = 0.1
        else : 
            vmin = 0.95*vmin
            vmax = 1.05*vmax
    v = np.linspace(vmin, vmax, nv, endpoint=True)

    # Plotting scalar filled contour
    if isinstance(mesh, mtri.triangulation.Triangulation):
        img = axe.tricontourf(mesh, data, v, cmap=cmap, **kwargs)
    elif isinstance(mesh, tuple):
        x, y = mesh
        img = axe.contourf(x, y, data, v, cmap=cmap, **kwargs)
    else:
        raise ValueError("Unknown mesh type")

    # Adding color bar if requested
    if colorbar:
        cbar = fig.colorbar(img, ax=axe, ticks=v)
        cbar.set_label(data_name)

    # Set frame default limits
    xlim, ylim = set_frame_limits(mesh)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])

    # Adding labels
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_scalar_contour(fig, axe, mesh, data,\
        x_label='', y_label='', data_name='data',\
        colorbar=True, vmin=None, vmax=None, nv=11,\
        color=None, cmap_name='jet', **kwargs):
    """
    Plot a 2d contour of scalar data on triangulation
    (matplotlib tricontour)

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param data (numpy.array) scalar data to plot
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param data_name (str) name of the data to display
    @param colorbar (bool) show colorbar (default: True)
    @param vmin (float) Minimal value of data to plot
    @param vmax (float) Maximal value of data to plot
    @param nv (integer) Number of sample for colorbar range (default 10)
    @param color (str) color of the contour lines (default: None)
    @param cmap_name (str) colormap of the contour lines (default: 'jet')
    @param kwargs (dict) rest of optional arguments given to tricontour
    """
    # Getting cmap object from name
    cmap = cm.get_cmap(name=cmap_name, lut=None)

    # Setting extrema
    vmin, vmax = set_extrema(data, vmin, vmax)
    if vmin == vmax:
        if vmin == 0:
            vmin = -0.1
            vmax = 0.1
        else : 
            vmin = 0.95*vmin
            vmax = 1.05*vmax
    v = np.linspace(vmin, vmax, nv, endpoint=True)

    # Plotting scalar contour
    if isinstance(mesh, mtri.triangulation.Triangulation):
        if color is None:
            img = axe.tricontour(mesh, data, v, cmap=cmap, **kwargs)
        else:
            img = axe.tricontour(mesh, data, v, colors=color, **kwargs)
    elif isinstance(mesh, tuple):
        x, y = mesh
        if color is None:
            img = axe.contour(x, y, data, v, cmap=cmap, **kwargs)
        else:
            img = axe.contour(x, y, data, v, colors=color, **kwargs)
    else:
        raise ValueError("Unknown mesh type")

    # Adding color bar if requested
    if colorbar:
        cbar = fig.colorbar(img, ax=axe, ticks=v)
        cbar.set_label(data_name)

    # Set frame default limits
    xlim, ylim = set_frame_limits(mesh)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])

    # Adding labels
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_vectors(fig, axe, mesh, data_x, data_y,
                   x_label='', y_label='', data_name='data',\
                   normalize=True,
                   scale=50, colorbar=True, vmin=None, vmax=None, nv=11,\
                   grid_resolution=None,
                   grid_xlim=None, grid_ylim=None,\
                   color=None, cmap_name='jet', **kwargs):
    """
    Plot 2d vectors (data_x, data_y) on triangulation
    (matplotlib quiver)

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param data_x (numpy.array) x component of the vector to plot
    @param data_y (numpy.array) y component of the vector to plot
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param data_name (str) Name of the data to display
    @param vmin (float) Minimal value of data to plot
    @param vmax (float) Maximal value of data to plot
    @param nv (integer) Number of sample for colorbar range (default 10)
    @param normalize (bool) normalize vectors (default: True)
    @param scale (float) scale of the vectors (default: 50)
    @param colorbar (bool) show colorbar (default: True)
    @param color (str) color of the contour lines (default: None)
    @param cmap_name (str) colormap of the contour lines (default: 'jet')
    @param kwargs (dict) rest of optional arguments given to quiver
    """
    # Getting cmap object from name
    cmap = cm.get_cmap(name=cmap_name, lut=None)

    # Defining vector locations (on regular grid or triangulation)
    if isinstance(mesh, mtri.triangulation.Triangulation):
        if grid_resolution is None:
            # Triangulation points
            x_i, y_i = mesh.x, mesh.y
        else:
            # Interpolate data_x and data_y on grid
            data_iterpolated, (x_i, y_i) = interpolate_on_grid(
                mesh, [data_x, data_y],
                grid_xlim=grid_xlim, grid_ylim=grid_ylim,
                grid_resolution=grid_resolution)
            data_x = data_iterpolated[0]
            data_y = data_iterpolated[1]

    elif isinstance(mesh, tuple):
        # User provided grid
        x_i, y_i = mesh

    else:
        raise ValueError("Unknown mesh type")

    # Normalize vector
    data_norm = np.sqrt(data_x**2 + data_y**2)
    if normalize:
        data_x = data_x / (data_norm + 1.e-8)
        data_y = data_y / (data_norm + 1.e-8)

    # Plotting colored vectors with cmap
    if color is None:
        img = axe.quiver(x_i, y_i,
                         data_x, data_y,
                         data_norm[:], scale=scale, cmap=cmap,
                         **kwargs)

        # Adding color bar if requested
        if colorbar:
            # Setting extrema
            vmin, vmax = set_extrema(data_norm, vmin, vmax)
            if vmin == vmax:
                if vmin == 0:
                    vmin = -0.1
                    vmax = 0.1
                else : 
                    vmin = 0.95*vmin
                    vmax = 1.05*vmax
            v = np.linspace(vmin, vmax, nv, endpoint=True)
            cbar = fig.colorbar(img, ax=axe, ticks=v)
            cbar.set_label(data_name)

    # Plotting unicolored vectors
    else:
        img = axe.quiver(x_i, y_i,
                         data_x, data_y,
                         scale=scale, color=color, **kwargs)

    # Set frame default limits
    xlim, ylim = set_frame_limits(mesh)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])

    # Adding labels
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_streamlines(fig, axe, mesh, data_x, data_y,\
               x_label='', y_label='', data_name='data',\
               grid_resolution=[500, 500],\
               grid_xlim=None, grid_ylim=None,\
               colorbar=True, vmin=None, vmax=None, nv=11,\
               density=1.5, arrowsize=1.5,\
               color=None, cmap_name='jet', linewidth=0.5, **kwargs):
    """
    Plot 2d streamlines based on vectorial data (data_x, data_y)
    (matplotlib streamplot on cartesian subgrid)

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw
    @param mesh (matplotlib.tri.Triangulation or tuple)
    triangular mesh or regular x,y grid
    @param data_x (numpy.array) x component of the vector to plot
    @param data_y (numpy.array) y component of the vector to plot
    @param x_label (string) Name of the x_label (default '')
    @param y_label (string) Name of the y_label (default '')
    @param data_name (str) Name of the data to display
    @param vmin (float) Minimal value of data to plot
    @param vmax (float) Maximal value of data to plot
    @param nv (integer) Number of sample for colorbar range (default 10)
    @param grid_resolution (tuple) number of grid point on x and y
    (default: [500, 500])
    @param colorbar (bool) show colorbar (default: True)
    @param density (float) density of the streamlines (default: 1.5)
    @param arrowsize (float) arrow size on strealines (default: 1.5)
    @param color (str) color of the streamlines (default: None)
    @param cmap_name (str) colormap of the contour lines (default: 'jet')
    @param linewidth (float) linewidth of the streamlines (default: 0.5)
    @param kwargs (dict) rest of optional arguments given to streamplot
    """
    # Getting cmap object from name
    cmap = cm.get_cmap(name=cmap_name, lut=None)

    # Interpolate data_x and data_y on grid
    if isinstance(mesh, mtri.triangulation.Triangulation):
        data, (x_i, y_i) = interpolate_on_grid(
            mesh, [data_x, data_y],
            grid_xlim=grid_xlim, grid_ylim=grid_ylim,
            grid_resolution=grid_resolution)
    elif isinstance(mesh, tuple):
        # User provided grid
        x_i, y_i = mesh
        data = [data_x, data_y]
    else:
        raise ValueError("Unknown mesh type")

    # Compute norm
    data_norm = np.sqrt(data[0]**2 + data[1]**2)

    # Plotting colored streamlines with cmap
    if color is None:
        img = axe.streamplot(x_i, y_i,
                             data[0],
                             data[1],
                             density=(density, density),
                             arrowsize=arrowsize,
                             color=data_norm, cmap=cmap,
                             linewidth=linewidth, **kwargs)

        # Adding color bar if requested
        if colorbar:
            # Setting extrema
            vmin, vmax = set_extrema(data_norm, vmin, vmax)
            if vmin == vmax:
                if vmin == 0:
                    vmin = -0.1
                    vmax = 0.1
                else:
                    vmin = 0.95*vmin
                    vmax = 1.05*vmax
            v = np.linspace(vmin, vmax, nv, endpoint=True)
            cbar = fig.colorbar(img.lines, ax=axe, ticks=v)
            cbar.set_label(data_name)

    # Plotting unicolored streamlines
    else:
        img = axe.streamplot(x_i, y_i,
                             data[0],
                             data[1],
                             density=(density, density),
                             arrowsize=arrowsize,
                             color=color, cmap=cmap,
                             linewidth=linewidth, **kwargs)

    # Set frame default limits
    xlim, ylim = set_frame_limits(mesh)
    axe.set_xlim(xlim[0], xlim[1])
    axe.set_ylim(ylim[0], ylim[1])

    # Adding labels
    axe.set_xlabel(x_label)
    axe.set_ylabel(y_label)

def plot2d_quadrangle_mesh(fig, axe, x, y, ikle, **kwargs):
    """
    Plotting a 2d spectrum data

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw

    @param ikle (numpy.array) Connectivity of quadrangles
    @param x (numpy.array) x coordinates of the points
    @param y (numpy.array) y coordinates of the points
    @param kwargs (dict) rest of optional arguments given to PolyCollection
    """

    # Creating an array of [x[i], y[i]] array
    x_y = np.c_[x, y]
    # Creating list of vertices
    verts = x_y[ikle]
    # Create collection of vertices for matplotlib
    p_c = mpl.collections.PolyCollection(verts, **kwargs)
    # Adding that to the axe
    axe.add_collection(p_c)

def plot2d_spectrum(fig, axe, x, y, ikle, data, **kwargs):
    """
    Plotting a 2d spectrum data

    @param fig (matplotlib.figure) matplotlib figure structure
    @param axe (matplotlib.axes) matplotlib axes on which to draw

    @param ikle (numpy.array) Connectivity of quadrangles
    @param x (numpy.array) x coordinates of the points
    @param y (numpy.array) y coordinates of the points
    @param data (numpy.array) Spectrum data
    @param kwargs (dict) rest of optional arguments given to scalar_map
    """

    #@todo add plot2d_scalar_map arguments
    # Building bogus triangulation by splitting quadrangles in two
    nelem, _ = ikle.shape
    triangles = np.zeros((nelem*2, 3))
    # Splitting quadrangles
    for i, elem in enumerate(ikle):
        i_1, i_2, i_3, i_4 = elem
        triangles[i] = [i_1, i_2, i_3]
        triangles[i+nelem] = [i_1, i_3, i_4]

    tri = mtri.Triangulation(x, y, triangles)

    # Potting our result
    plot2d_scalar_map(fig, axe, tri, data, **kwargs)
