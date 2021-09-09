"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Functions to run the API of Mascaret
"""
# =============== Libraries ===============
# System handle
import os.path  # files path
from shutil import copyfile  # copy files

import numpy as np

# Mascaret class
from data_manip.formats.mascaretgeo_file import MascaretGeoFile, Reach, Section
from telapy.api.masc import Mascaret

# Our functions
from auto_geo.geometries import import_geometry, get_profiles
from auto_geo.checks import is_reach_upside_down
from auto_geo.reach_treatment import determine_dwnstr_h


# =========================================


def create_mascaret_directory(mascaret_wking):
    """
    Create the mascaret directory if it does not exist

    Parameters
    ----------
    mascaret_wking : str
        Mascaret working directory path + name.

    Returns
    -------
    None.

    """
    if not os.path.exists(mascaret_wking):  # Creation if not already done
        os.mkdir(mascaret_wking)


def copy_geometry_file(copy_geo, geometry_file):
    """
    Copy the geometry file (in 'geometry_file') to 'copy_geo' making sure the
    pks are in ascending order

    Parameters
    ----------
    copy_geo,geometry_file : str
        File path + name (.geo)

    Returns
    -------
    None.

    """
    old_geo = MascaretGeoFile(geometry_file, 'geo')  # .geo format
    old_reach, n_sections, pks = import_geometry(geometry_file)
    # Mascaret likes smallest pks to largest so we need to check
    if not is_reach_upside_down(old_reach):  # We just copy the file
        copyfile(geometry_file, copy_geo)  # Copy of the geo file
    else:  # It is not, so we are going to create a good one
        new_geo = MascaretGeoFile(copy_geo, mode='write')  # New geo file
        new_reach = Reach(1, old_reach.name)
        new_geo.has_layers = old_geo.has_layers
        nlayers = old_geo.nlayers
        new_geo.nlayers = nlayers
        for i_sect in range(n_sections - 1, -1, -1):  # Going backwards
            new_section = Section(i_sect + 1, pks[i_sect])  # Create section
            old_section = old_reach.sections[i_sect + 1]  # Copy from real geo
            new_section.set_points_from_trans(old_section.y, old_section.z)
            new_reach.add_section(new_section)  # Add the section to the reach
        new_geo.add_reach(new_reach)  # Add the reach to the geo
        new_geo.save(copy_geo)  # Save the file at output location


def create_boundary_files(mascaret_wking, inflow,
                          normal_height, reach, dwstr_z, K,
                          n_aff, aff_infos):
    """
    Create two .loi files for the boundary conditions
    hydrogramme.loi and limnigramme.loi
    Respectively the upstream discharge (constant over 1s) and the downstream
    elevation (constant over 1s)

    Parameters
    ----------
    mascaret_wking : str
        Working directory path to create the files.
    inflow : float
        Inflow discharge in m3/s.
    normal_height : bool
        True if we calculate the normal height, otherwise the downstream
        elevation is given in 'dwstr_z'
    reach : Reach class
        Reach, used if 'normal_height'
    dwstr_z : float
        Downstream elevation in meter
    K : float
        Strickler coefficient, used if 'normal_height'
    n_aff : int
        Number of affluents of the reach, default = 0
    aff_infos : Numpy array, size = (n_aff, 2)
        [pk1, inflow1
         pk2, inflow2
         ...         ]
        where
            o pk : float
                pk where is located the affluent
            o inflow : float
                Inflow from this affluent in m3/s

    Returns
    -------
    None.

    """
    if normal_height:  # We determine the normal height to get the elevation
        inflow_tot = inflow  # Cumulate the inflow from all affluents
        for i in range(n_aff):
            inflow_tot += aff_infos[i, 1]
        dwstr_z = determine_dwnstr_h(reach, inflow_tot, K)

    # Boundary conditions files for the main reach
    f = open(os.path.join(mascaret_wking, "hydrogramme.loi"),
             "w")
    f.write("# loi_1_hydrogramme\n# Temps (s) Debit\n         S\n")
    f.write(f' 0.0 {inflow:.1f}\n 2.0 {inflow:.1f}')
    f.close()

    f = open(os.path.join(mascaret_wking, "limnigramme.loi"),
             "w")
    f.write("# loi_2_limnigramme\n# Temps (s) Cote\n         S\n")
    f.write(f' 0.0 {dwstr_z:.1f}\n 2.0 {dwstr_z:.1f}')
    f.close()

    # The affluents
    for i_aff in range(n_aff):
        pk_aff, inflow_aff = aff_infos[i_aff, :]
        name = 'hydrogramme_aff' + str(i_aff + 1) + '.loi'
        heading = "# loi_" + str(i_aff + 3) + \
                  "_hydrogramme\n# Temps (s) Debit\n         S\n"
        f = open(os.path.join(mascaret_wking, name), "w")
        f.write(heading)
        f.write(f' 0.0 {inflow_aff:.1f}\n 2.0 {inflow_aff:.1f}')
        f.close()


def get_number_plani(geometry_file):
    """
    Returns the number of planimetrage steps of 1m for this geometry

    Parameters
    ----------
    geometry_file : str
        Geometry file path + name.

    Returns
    -------
    n_plani : int
        Number of planimetrage steps.

    """
    reach, n_sections, pks = import_geometry(geometry_file)
    extremums = np.zeros((n_sections, 2))
    for i_sect in range(n_sections):
        y_values, z_values = get_profiles(reach, i_sect)
        extremums[i_sect, :] = [min(z_values), max(z_values)]
    h = extremums[:, 1] - extremums[:, 0]
    n_plani = int(max(h)) + 1
    return n_plani


def generation_xcas(path, x_lim, K, geo_name, n_profils, dx,
                    n_aff, aff_infos):
    """ Generation of the xcas file

    The xcas file was copied from fudaa-mascaret with the following parameters:
        > SARAP core
        > dt = 1s
        > T = 1s [only one time step]
        > Planimetrage space step = 1 m
        > One reach, no stockage zones, no major bed
        > Stricker law
        > Defaults values for general parameters
        > Boundary conditions are constant Q upstream and z_water downstream
        or normal depth downstream (if 'normal_height')
        > Output variables: wet area, water height, water elevation
        > Results files : results.lis results.opt
    Its name is "mascaret.xcas"

    Parameters
    ----------
    path : str
        Path of the working directory for mascaret
    x_lim : list of 2 floats
        The min and the max pk (in that particular order)
    K : float
        Strickler coefficient
    geo_name : str
        Name of the geometry file
    n_profils : int
        Number of sections
    dx : float
        Spacestep for the mesh
    n_aff : int
        Number of affluents of the reach, default = 0
    aff_infos : Numpy array, size = (n_aff, 2)
        [pk1, inflow1
         pk2, inflow2
         ...         ]
        where
            o pk : float
                pk where is located the affluent
            o inflow : float
                Inflow from this affluent in m3/s

    Returns
    -------
    None.

    """

    # Number of planimetrage steps for the given geometry
    geometry_file = os.path.join(path, geo_name)
    n_pas = get_number_plani(geometry_file)

    # The xcas file to be written
    filename = os.path.join(path, "mascaret.xcas")
    f = open(filename, "w")
    content = f"""\
<?xml version="1.0" encoding="ISO-8859-1"?>
<!DOCTYPE fichierCas SYSTEM "mascaret-1.0.dtd">
<fichierCas>
  <parametresCas>
    <parametresGeneraux>
      <versionCode>3</versionCode>
      <code>1</code>
      <fichMotsCles>mascaret.xcas</fichMotsCles>
      <dictionaire>dico.txt</dictionaire>
      <progPrincipal>princi.f</progPrincipal>
      <sauveModele>false</sauveModele>
      <fichSauvModele>mascaret.tmp</fichSauvModele>
      <validationCode>false</validationCode>
      <typeValidation>1</typeValidation>
      <presenceCasiers>false</presenceCasiers>
    </parametresGeneraux>
    <parametresModelePhysique>
      <perteChargeConf>false</perteChargeConf>
      <compositionLits>1</compositionLits>
      <conservFrotVertical>false</conservFrotVertical>
      <elevCoteArrivFront>0.05</elevCoteArrivFront>
      <interpolLinStrickler>false</interpolLinStrickler>
      <debordement>
        <litMajeur>false</litMajeur>
        <zoneStock>false</zoneStock>
      </debordement>
    </parametresModelePhysique>
    <parametresNumeriques>
      <calcOndeSubmersion>false</calcOndeSubmersion>
      <froudeLimCondLim>1000.0</froudeLimCondLim>
      <traitImplicitFrot>false</traitImplicitFrot>
      <hauteurEauMini>0.005</hauteurEauMini>
      <implicitNoyauTrans>false</implicitNoyauTrans>
      <optimisNoyauTrans>false</optimisNoyauTrans>
      <perteChargeAutoElargissement>false</perteChargeAutoElargissement>
      <termesNonHydrostatiques>false</termesNonHydrostatiques>
      <apportDebit>0</apportDebit>
      <attenuationConvection>false</attenuationConvection>
    </parametresNumeriques>
    <parametresTemporels>
      <pasTemps>1.0</pasTemps>
      <tempsInit>0.0</tempsInit>
      <critereArret>2</critereArret>
      <nbPasTemps>2</nbPasTemps>
      <tempsMax>2.0</tempsMax>
      <pasTempsVar>false</pasTempsVar>
      <nbCourant>0.8</nbCourant>
      <coteMax>0.0</coteMax>
      <abscisseControle>0.0</abscisseControle>
      <biefControle>1</biefControle>
    </parametresTemporels>
    <parametresGeometrieReseau>
      <geometrie>
        <fichier>{geo_name}</fichier>
        <format>2</format>
        <profilsAbscAbsolu>false</profilsAbscAbsolu>
      </geometrie>
      <listeBranches>
        <nb>1</nb>
        <numeros>1</numeros>
        <abscDebut>{x_lim[0]}</abscDebut>
        <abscFin>{x_lim[1]}</abscFin>
        <numExtremDebut>1</numExtremDebut>
        <numExtremFin>2</numExtremFin>
      </listeBranches>
      <listeNoeuds>
        <nb>0</nb>
        <noeuds/>
      </listeNoeuds>
      <extrLibres>
        <nb>2</nb>
        <num>1 2</num>
        <numExtrem>1 2</numExtrem>
        <noms>
          <string>limite1</string>
          <string>limite2</string>
        </noms>
        <typeCond>1 2</typeCond>
        <numLoi>1 2</numLoi>
      </extrLibres>
    </parametresGeometrieReseau>
    <parametresConfluents>
      <nbConfluents>0</nbConfluents>
      <confluents/>
    </parametresConfluents>
    <parametresPlanimetrageMaillage>
      <methodeMaillage>5</methodeMaillage>
      <planim>
        <nbPas>{n_pas}</nbPas>
        <nbZones>1</nbZones>
        <valeursPas>1.0</valeursPas>
        <num1erProf>1</num1erProf>
        <numDerProf>{n_profils}</numDerProf>
      </planim>
      <maillage>
        <modeSaisie>2</modeSaisie>
        <sauvMaillage>false</sauvMaillage>
        <maillageClavier>
          <nbSections>0</nbSections>
          <nbPlages>1</nbPlages>
          <num1erProfPlage>1</num1erProfPlage>
          <numDerProfPlage>{n_profils}</numDerProfPlage>
          <pasEspacePlage>{dx:.1f}</pasEspacePlage>
          <nbZones>0</nbZones>
        </maillageClavier>
      </maillage>
    </parametresPlanimetrageMaillage>
    <parametresSingularite>
      <nbSeuils>0</nbSeuils>
    </parametresSingularite>
""" + generate_affluent_part(n_aff, aff_infos) + f"""
    <parametresCalage>
      <frottement>
        <loi>1</loi>
        <nbZone>1</nbZone>
        <numBranche>1</numBranche>
        <absDebZone>{x_lim[0]}</absDebZone>
        <absFinZone>{x_lim[1]}</absFinZone>
        <coefLitMin>{K:.1f}</coefLitMin>
        <coefLitMaj>{K:.1f}</coefLitMaj>
      </frottement>
      <zoneStockage>
        <nbProfils>0</nbProfils>
        <numProfil>-0</numProfil>
        <limGauchLitMaj>-0</limGauchLitMaj>
        <limDroitLitMaj>-0</limDroitLitMaj>
      </zoneStockage>
    </parametresCalage>
    <parametresLoisHydrauliques>
      <nb>{2 + n_aff}</nb>
      <lois>
        <structureParametresLoi>
          <nom>loi_1_hydrogramme</nom>
          <type>1</type>
          <donnees>
            <modeEntree>1</modeEntree>
            <fichier>hydrogramme.loi</fichier>
            <uniteTps>-0</uniteTps>
            <nbPoints>-0</nbPoints>
            <nbDebitsDifferents>-0</nbDebitsDifferents>
          </donnees>
        </structureParametresLoi>
        <structureParametresLoi>
          <nom>loi_2_limnigramme</nom>
          <type>2</type>
          <donnees>
            <modeEntree>1</modeEntree>
            <fichier>limnigramme.loi</fichier>
            <uniteTps>-0</uniteTps>
            <nbPoints>-0</nbPoints>
            <nbDebitsDifferents>-0</nbDebitsDifferents>
          </donnees>
        </structureParametresLoi>
""" + generate_affluent_laws(n_aff) + """\
      </lois>
    </parametresLoisHydrauliques>
    <parametresConditionsInitiales>
      <repriseEtude>
        <repriseCalcul>false</repriseCalcul>
      </repriseEtude>
      <ligneEau>
        <LigEauInit>false</LigEauInit>
        <modeEntree>2</modeEntree>
        <formatFichLig>1</formatFichLig>
        <nbPts>0</nbPts>
        <branche>-0</branche>
        <abscisse>-0</abscisse>
        <cote>-0</cote>
        <debit>-0</debit>
      </ligneEau>
    </parametresConditionsInitiales>
    <parametresImpressionResultats>
      <titreCalcul>Etude hydraulique1d</titreCalcul>
      <impression>
        <impressionGeometrie>false</impressionGeometrie>
        <impressionPlanimetrage>false</impressionPlanimetrage>
        <impressionReseau>false</impressionReseau>
        <impressionLoiHydraulique>false</impressionLoiHydraulique>
        <impressionligneEauInitiale>false</impressionligneEauInitiale>
        <impressionCalcul>true</impressionCalcul>
      </impression>
      <pasStockage>
        <premPasTpsStock>1</premPasTpsStock>
        <pasStock>1</pasStock>
        <pasImpression>1</pasImpression>
      </pasStockage>
      <resultats>
        <fichResultat>mascaret_ecr.opt</fichResultat>
        <postProcesseur>2</postProcesseur>
      </resultats>
      <listing>
        <fichListing>mascaret.lis</fichListing>
      </listing>
      <fichReprise>
        <fichRepriseEcr>mascaret_ecr.rep</fichRepriseEcr>
      </fichReprise>
      <rubens>
        <ecartInterBranch>1.0</ecartInterBranch>
      </rubens>
      <stockage>
        <option>1</option>
        <nbSite>0</nbSite>
      </stockage>
    </parametresImpressionResultats>
    <parametresVariablesCalculees>
      <variablesCalculees>false false false false false false false false \
false false false false false false false</variablesCalculees>
    </parametresVariablesCalculees>
    <parametresVariablesStockees>
      <variablesStockees>true false false false false true false false false \
false false false false false false false false false false false false false \
true false false false false false false false false false false false false \
false false false false false false false</variablesStockees>
    </parametresVariablesStockees>
  </parametresCas>
</fichierCas>"""
    f.write(content)
    f.close()


def generate_affluent_part(n_aff, aff_info):
    """
    Generate the str part of the xcas file concerning the affluents

    Parameters
    ----------
    n_aff : int
        Number of affluents of the reach, default = 0
    aff_info : Numpy array, size = (n_aff, 2)
        [pk1, inflow1
         pk2, inflow2
         ...         ]
        where
            o pk : float
                pk where is located the affluent
            o inflow : float
                Inflow from this affluent in m3/s

    Returns
    -------
    aff_part : str
        Part in the xcas file concerning the affluents

    """
    if n_aff == 0:
        aff_part = '    <parametresApportDeversoirs/>'
    else:
        aff_sort_cres = aff_info[np.argsort(aff_info[:, 0])]  # Sort by pks
        # Smaller pk first
        index_sort = np.argsort(aff_info[:, 0]) + 1
        names = ""
        numBranche = ""
        abscisses = ""
        longueurs = ""
        numLoi = ""
        for i_aff in range(n_aff):
            pk_aff, inflow_aff = aff_sort_cres[i_aff, :]
            names += f'          <string>Debit apport-Singularite n\
{index_sort[i_aff]}</string>\n'
            if i_aff != 0:
                numBranche += ' '  # Add a space if not the first
                abscisses += ' '
                longueurs += ' '
                numLoi += ' '
            numBranche += '1'
            abscisses += f'{pk_aff:.1f}'
            longueurs += '0.0'
            numLoi += f'{index_sort[i_aff] + 2}'

        aff_part = f"""\
    <parametresApportDeversoirs>
      <debitsApports>
        <nbQApport>{n_aff}</nbQApport>
        <noms>
""" + names + """\
        </noms>
        <numBranche>""" + numBranche + """</numBranche>
        <abscisses>""" + abscisses + """</abscisses>
        <longueurs>""" + longueurs + """</longueurs>
        <numLoi>""" + numLoi + """</numLoi>
      </debitsApports>
    </parametresApportDeversoirs>"""
    return aff_part


def generate_affluent_laws(n_aff):
    """
    Generate the law part about affluent laws in xcas file

    Parameters
    ----------
    n_aff : int
        Number of affluents of the reach, default = 0

    Returns
    -------
    aff_laws : str
        Part in the xcas file concerning the affluents laws

    """
    aff_laws = ''
    for i_aff in range(n_aff):
        name = 'loi_' + str(i_aff + 3) + '_hydrogramme'
        file = 'hydrogramme_aff' + str(i_aff + 1) + '.loi'
        aff_law = """\
        <structureParametresLoi>
          <nom>""" + name + """</nom>
          <type>1</type>
          <donnees>
            <modeEntree>1</modeEntree>
            <fichier>""" + file + """</fichier>
            <uniteTps>-0</uniteTps>
            <nbPoints>-0</nbPoints>
            <nbDebitsDifferents>-0</nbDebitsDifferents>
          </donnees>
        </structureParametresLoi>\n"""
        aff_laws += aff_law
    return aff_laws


def generate_study_files(geometry_file_name, mascaret_wking, n_aff):
    """
    Generate the lists of study files for mascaret

    Parameters
    ----------
    geometry_file_name : str
        Geometry file name (.geo)
    mascaret_wking : str
        Mascaret working directory path + name.
    n_aff : int
        Number of affluents.

    Returns
    -------
    study_files : list of 2 lists of str
        [ files_name, files_type]
        Example :
        files_name = [['mascaret.xcas', geometry_file_name, 'hydrogramme.loi',
                  'limnigramme.loi']]
        files_type = ['xcas', 'geo', 'loi', 'loi']

    """
    # Mascaret files:
    #  - files_name : list of file names needed for the simulation
    #  - files_type : list of the extension of files (with same index)
    # Warning : for listin file the extension is 'listing'

    files_name = ['mascaret.xcas', geometry_file_name, 'hydrogramme.loi',
                  'limnigramme.loi']
    files_type = ['xcas', 'geo', 'loi', 'loi']
    for i_aff in range(n_aff):
        files_name.append('hydrogramme_aff' + str(i_aff + 1) + '.loi')
        files_type.append('loi')  # Add the affluents laws
    # Add the working directory path
    for i in range(len(files_name)):
        files_name[i] = os.path.join(mascaret_wking, files_name[i])

    # The two lists can be encapsulated in a single one
    study_files = [files_name, files_type]
    return study_files


def run_mascaret_permanent(study_files, n_sections):
    """
    Initialize at z=q=0 and run the mascaret model
    Returns the wet area, the water elevation and the water depth

    Parameters
    ----------
    study_files : list of of 2 lists of str
        study_files = [files_name, files_type]
        files_name = ['mascaret.xcas', geometry_file_name, 'hydrogramme.loi',
                  'limnigramme.loi']
        files_type = ['xcas', 'geo', 'loi', 'loi']
    n_sections : int
        Number of sections

    Returns
    -------
    z_water : Numpy array
        Water elevations
    z_bottom : numpy array
        Bottom elevations
    wet_area : Numpy array
        Wet areas
    h_water : Numpy array
        Water depths
    x_mesh : Numpy array
        Mesh pks

    """
    # Creation of a mascaret model
    masc = Mascaret()
    masc.create_mascaret(iprint=0)

    # Import model
    masc.import_model(study_files[0], study_files[1])

    # Initialization with init_hydro at 0
    z_val = [0.] * n_sections
    q_val = [0.] * n_sections
    masc.init_hydro(z_val, q_val)

    # Run sim
    masc.compute(0., 1., 1.)  # t0, t_max, dt  [s]
    z_water, q_res = masc.get_hydro()
    n_mesh = len(z_water)
    z_bottom = np.zeros(n_mesh)
    x_mesh = np.zeros(n_mesh)
    wet_area = np.zeros(n_mesh)
    h_water = np.zeros(n_mesh)
    for i in range(n_mesh):
        x_mesh[i] = masc.get('Model.X', i, 1, 0)
        z_bottom[i] = masc.get('Model.Zbot', i, 1, 0)
        wet_area[i] = masc.get('State.S1', i, 1, 0)
        h_water[i] = masc.get('State.Y', i, 1, 0)
        # State.Z = water level
    del masc
    return z_water, z_bottom, wet_area, h_water, x_mesh
