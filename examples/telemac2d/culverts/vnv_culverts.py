
"""
Validation script for culverts (T2D)
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """
    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 3
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """
        basecasename = 't2d_culverts'
        basetitle = 'CULVERT 6C - OPTION 1 - FTYP 0'
        baseresultname = 'r2d_culverts'
        basegeoname = 'geo_culverts_'

        # Different boundary conditions to test flow types
        N_bnd_conditions = give_nb_boundary_conditions()
        bnd_values = give_boundary_prescribed_elevations()

        # Different options for culverts (OPTION FOR CULVERTS)
        N_opts = give_nb_opts()
        opts = give_opts()

        # Different culvert geometry
        N_culv = give_nb_culvert()
        culvert_filenames = give_culvert_filenames()

        # Initialization
        i=0 # N° of study
        casfilename = basecasename+'.cas'

        for i_culv in range(N_culv):
            for i_opt in range(N_opts):
                for i_bnd in range(N_bnd_conditions):
                    if i==0:
                        # No modification for fist case
                        self.add_study('vnv_' + str(i + 1),
                                       'telemac2d',
                                       casfilename)
                    else:
                        cas = TelemacCas(casfilename, get_dico('telemac2d'))
                        # Change culvert file
                        culvertfilename = culvert_filenames[i_culv] \
                                          + '.txt'
                        cas.set('CULVERTS DATA FILE', culvertfilename)
                        # Change boundary condition
                        reverse_us_ds = [bnd_values[i_bnd][1],
                                         bnd_values[i_bnd][0]]
                        cas.set('PRESCRIBED ELEVATIONS', reverse_us_ds)
                        # Change culvert option
                        cas.set('OPTION FOR CULVERTS', opts[i_opt])
                        # Change initial conditions to converge faster
                        new_previousfile = basegeoname + str(i_bnd) +\
                                           '.slf'
                        cas.set('PREVIOUS COMPUTATION FILE',
                                new_previousfile)
                        # Update name
                        title = give_culvert_name(i_culv) +\
                            basetitle[11:20] + str(opts[i_opt]) +\
                                basetitle[21:-1] + str(i_bnd)
                        print(title)
                        cas.set('TITLE', title)
                        # Update result file
                        res_filename = baseresultname+ '_'+\
                                        give_culvert_nickname(i_culv) +\
                                        '_opt'+str(opts[i_opt])+\
                                        '_'+str(i_bnd)+'.slf'
                        cas.set('RESULTS FILE', res_filename)
                        # Move into new cas file
                        newcasfile = basecasename +'_'+\
                                        give_culvert_nickname(i_culv) +\
                                     '_opt'+str(opts[i_opt]) +\
                                      '_' + str(i_bnd) +'.cas'

                        # Create study
                        self.add_study('vnv_' + str(i+1),
                                       'telemac2d',
                                       newcasfile,
                                       cas=cas)
                        del cas
                    i+=1 # Next study


    def _check_results(self):
        """
        Post-treatment processes
        """
        from postel.parser_output import OutputFileData

        listing = OutputFileData("t3d_culvert.cas_2022-11-01-10h03min00s.sortie")
        listing.get_culvert_discharge()
        
        # # Comparison with the last time frame of the reference file.
        # self.check_epsilons('vnv_1:T2DRES',
        #                     'f2d_digue.slf',
        #                     eps=[1.E-6])
        #
        # # Comparison with the last time frame of the reference file.
        # self.check_epsilons('vnv_2:T2DRES',
        #                     'f2d_digue.slf',
        #                     eps=[1.E-6])
        #
        # # Comparison between sequential and parallel run.
        # self.check_epsilons('vnv_1:T2DRES',
        #                     'vnv_2:T2DRES',
        #                     eps=[1.E-6])


    def _post(self):
        """
        Post-treatment processes
        """

#         from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines
#         # Getting files
# #        vnv_1_t2dgeo = self.get_study_file('vnv_1:T2DGEO')
# #        res_vnv_1_t2dgeo = TelemacFile(vnv_1_t2dgeo)
#         res_vnv_1_t2dgeo, _ = self.get_study_res('vnv_1:T2DGEO', load_bnd=True)
#         vnv_1_t2dres = self.get_study_file('vnv_1:T2DRES')
#         res_vnv_1_t2dres = TelemacFile(vnv_1_t2dres)
#
#         #Plotting mesh
#         vnv_plot2d('',
#                    res_vnv_1_t2dgeo,
#                    plot_mesh=True,
#                    annotate_bnd=True,
#                    fig_size=(10, 8),
#                    fig_name='img/Mesh')
#
#         # Plotting BOTTOM at 0
#         vnv_plot2d('BOTTOM',
#                    res_vnv_1_t2dres,
#                    record=0,
#                    cbar_label='Bottom elevation (m)',
#                    filled_contours=True,
#                    fig_size=(10, 8),
#                    fig_name='img/Bathy')
#
#         # Plotting FREE SURFACE at 0
#         vnv_plot2d('FREE SURFACE',
#                    res_vnv_1_t2dres,
#                    record=0,
#                    cbar_label='Free surface (m)',
#                    filled_contours=True,
#                    fig_size=(10, 8),
#                    fig_name='img/FreeSurface_t0')
#
#         # Plotting WATER DEPTH at 0
#         vnv_plot2d('WATER DEPTH',
#                    res_vnv_1_t2dres,
#                    record=0,
#                    cbar_label='Water depth (m)',
#                    filled_contours=True,
#                    plot_mesh=True,
#                    fig_size=(10, 8),
#                    fig_name='img/WaterDepth_t0')
#
#         # Plotting FREE SURFACE over polyline over record 0
#         vnv_plot1d_polylines('FREE SURFACE',
#                              res_vnv_1_t2dres,
#                              poly=[[0, -200], [1250, -200]],
#                              record=0,
#                              fig_size=(12, 5),
#                              fig_name='img/FreeSurfaceSection',
#                              plot_bottom=True)
#
#         # Plotting FREE SURFACE at -1
#         vnv_plot2d('FREE SURFACE',
#                    res_vnv_1_t2dres,
#                    record=-1,
#                    cbar_label='Free surface (m)',
#                    filled_contours=True,
#                    fig_size=(10, 8),
#                    fig_name='img/FreeSurface_tf')
#
#         # Plotting FREE SURFACE at time 12000
#         vnv_plot2d('FREE SURFACE',
#                    res_vnv_1_t2dres,
#                    time=12000,
#                    cbar_label='Free surface (m)',
#                    filled_contours=True,
#                    streamlines=True,
#                    fig_size=(10, 8),
#                    fig_name='img/FreeSurface_12000s')
#
#         # Plotting FREE SURFACE at time 14000
#         vnv_plot2d('FREE SURFACE',
#                    res_vnv_1_t2dres,
#                    time=14000,
#                    cbar_label='Free surface (m)',
#                    filled_contours=True,
#                    streamlines=True,
#                    fig_size=(10, 8),
#                    fig_name='img/FreeSurface_14000s')
#
#         # Closing files
#         res_vnv_1_t2dgeo.close()
#         res_vnv_1_t2dres.close()

def give_boundary_prescribed_elevations():
    """
    Upstream/Downstream elevations for each case

    Returns
    -------
        List of [S1, S2]
    """
    return [[3.0, 2.0],
            [4.1, 2.0],
            [5.6, 2.0],
            [5.6, 4.6],
            [4.1, 3.0]]

def give_ftype_names():
    return ['0', '1', '5/6', '4', '2/3']

def give_opts():
    return [1, 2]

def give_opt_name(i):
    opts = give_opts()
    if i==opts[0]:
        return 'Carlier'
    elif i==opts[1]:
        return 'Bodhaine'
    else:
        raise ValueError('Option is not in {}'.format(opts))

def give_nb_boundary_conditions():
    return len(give_boundary_prescribed_elevations())

def give_nb_opts():
    return len(give_opts())

def give_culvert_filenames():
    original_culverts = ['culvert6_circ_steep',
            'culvert6_rec_smooth']
    reverse_culverts = []
    for k in range(len(original_culverts)):
        reverse_culverts.append('trevluc'+original_culverts[k][7:])
    return original_culverts + reverse_culverts

def give_nb_culvert():
    return len(give_culvert_filenames())

def give_culvert_name(i):
    names = ['CULVERT 6C',
            'CULVERT 6R',
            'TREVLUC 6C',
            'TREVLUC 6R']
    return names[i]


def give_culvert_nickname(i):
    nicknames = ['C6C',
                 'C6R',
                 'T6C',
                 'T6R']
    return  nicknames[i]