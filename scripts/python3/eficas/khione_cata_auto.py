
# -*- coding: latin-1 -*-

from Accas import *
class DateJJMMAAAA:
  def __init__(self):
    self.ntuple=3

  def __convert__(self,valeur):
    if type(valeur) == types.StringType: return None
    if len(valeur) != self.ntuple: return None
    return valeur

  def info(self):
    return "Date : jj/mm/aaaa "

  __repr__=info
  __str__=info

class grma(GEOM):
  pass

import types
class Tuple:
  def __init__(self,ntuple):
    self.ntuple=ntuple

  def __convert__(self,valeur):
    if type(valeur) == types.StringType:
      return None
    if len(valeur) != self.ntuple:
      return None
    return valeur

  def info(self):
    return "Tuple de %s elements" % self.ntuple



JdC = JDC_CATA (code = 'KHIONE',
                execmodul = None,
                )
# =======================================================================
# Catalog entry for the MAP function : c_pre_interfaceBody_mesh
# =======================================================================

VERSION_CATALOGUE="V8P1"
# -----------------------------------------------------------------------
INPUT_OUTPUT__FILES = PROC(nom= "INPUT_OUTPUT__FILES",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    GEOMETRY_FILE_FORMAT = SIMP(statut ='f',
#   -----------------------------------
        typ = 'TXM',
        into = ['SERAFIN','SERAFIND','MED'],
        defaut = 'SERAFIN?',
        fr = """FORMAT DU FICHIER DE GEOMETRIE.
LES VALEURS POSSIBLES SONT :
- SERAFIN : FORMAT STANDARD SIMPLE PRECISION POUR TELEMAC;
- SERAFIND: FORMAT STANDARD DOUBLE PRECISION POUR TELEMAC;
- MED     : FORMAT MED BASE SUR HDF5""",
        ang = """GEOMETRY FILE FORMAT.
POSSIBLE VALUES ARE:
- SERAFIN : CLASSICAL SINGLE PRECISION FORMAT IN TELEMAC;
- SERAFIND: CLASSICAL DOUBLE PRECISION FORMAT IN TELEMAC;
- MED     : MED FORMAT BASED ON HDF5""",
    ),
#   -----------------------------------
    REFERENCE_FILE_FORMAT = SIMP(statut ='f',
#   -----------------------------------
        typ = 'TXM',
        into = ['SERAFIN','SERAFIND','MED'],
        defaut = 'SERAFIN?',
        fr = """FORMAT DU FICHIER HYDRODYNAMIQUE.
LES VALEURS POSSIBLES SONT :
- SERAFIN : FORMAT STANDARD SIMPLE PRECISION POUR TELEMAC;
- SERAFIND: FORMAT STANDARD DOUBLE PRECISION POUR TELEMAC;
- MED     : FORMAT MED BASE SUR HDF5""",
        ang = """HYDRODYNAMIC FILE FORMAT.
POSSIBLE VALUES ARE:
- SERAFIN : CLASSICAL SINGLE PRECISION FORMAT IN TELEMAC;
- SERAFIND: CLASSICAL DOUBLE PRECISION FORMAT IN TELEMAC;
- MED     : MED FORMAT BASED ON HDF5""",
    ),
#   -----------------------------------
    RESULTS_FILE_FORMAT = SIMP(statut ='f',
#   -----------------------------------
        typ = 'TXM',
        into = ['SERAFIN','SERAFIND','MED'],
        defaut = 'SERAFIN?',
        fr = """FORMAT DU FICHIER DES RESULTATS.
LES VALEURS POSSIBLES SONT :
- SERAFIN : FORMAT STANDARD SIMPLE PRECISION POUR TELEMAC;
- SERAFIND: FORMAT STANDARD DOUBLE PRECISION POUR TELEMAC;
- MED     : FORMAT MED BASE SUR HDF5""",
        ang = """RESULTS FILE FORMAT.
POSSIBLE VALUES ARE:
- SERAFIN : CLASSICAL SINGLE PRECISION FORMAT IN TELEMAC;
- SERAFIND: CLASSICAL DOUBLE PRECISION FORMAT IN TELEMAC;
- MED     : MED FORMAT BASED ON HDF5""",
    ),
#   -----------------------------------
    THERMOICE_SWITH = SIMP(statut ='f',
#   -----------------------------------
        typ = bool,
        defaut = False,
        fr = """""",
        ang = """ICE THERMODYNAMICS""",
    ),
#   -----------------------------------
    BREAKUP_SWITCH = SIMP(statut ='f',
#   -----------------------------------
        typ = bool,
        defaut = False,
        fr = """""",
        ang = """BREAKUP CALCULATION""",
    ),
#   -----------------------------------
    NAMES = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        STEERING_FILE = SIMP(statut ='f',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'),
            defaut = '',
            fr = """NOM DU FICHIER CONTENANT LES PARAMETRES DU CALCUL
DES GLACES A REALISER. DONNE PAR L''UTILISATEUR.""",
            ang = """NAME OF THE FILE CONTAINING PARAMETERS OF THE ICE
COMPUTATION. PROVIDED BY THE USER.""",
        ),
#       -----------------------------------
        FORTRAN_FILE = SIMP(statut ='f',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'), max='**',
            defaut = '',
            fr = """NOM DU FICHIER FACULTATIF FORTRAN A SOUMETTRE.""",
            ang = """NAME OF OPTIONAL FORTRAN FILE TO BE SUBMITTED.""",
        ),
#       -----------------------------------
        BOUNDARY_CONDITIONS_FILE = SIMP(statut ='f',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'), max='**',
            fr = """NOM DU FICHIER CONTENANT LES TYPES DE CONDITIONS AUX LIMITES.
CE FICHIER EST REMPLI DE FACON AUTOMATIQUE PAR LE MAILLEUR AU MOYEN DE
COULEURS AFFECTEES AUX NOEUDS DES FRONTIERES DU DOMAINE DE CALCUL.""",
            ang = """NAME OF THE FILE CONTAINING THE TYPES OF BOUNDARY CONDITIONS.
THIS FILE IS FILLED AUTOMATICALLY BY THE MESH GENERATOR THROUGH
THROUGH COLOURS THAT ARE ASSIGNED TO THE BOUNDARY NODES.""",
        ),
    ),
)
# -----------------------------------------------------------------------
INPUT_OUTPUT__INFORMATION = PROC(nom= "INPUT_OUTPUT__INFORMATION",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    COMPUTATIONAL_INFORMATION = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        TITLE = SIMP(statut ='f',
#       -----------------------------------
            typ = 'TXM',
            defaut = '',
            fr = """TITRE DU CAS ETUDIE. CE TITRE SERA INSCRIT DANS LES SORTIES.""",
            ang = """TITLE OF THE CASE BEING CONSIDERED.
THIS TITLE SHALL BE WRITTEN IN THE PRINTOUTS.""",
        ),
#       -----------------------------------
        COMPUTATION_CONTINUED = SIMP(statut ='f',
#       -----------------------------------
            typ = bool,
            defaut = [False],
            fr = """Determine si le calcul en cours est independant de tout autre
resultat ou est une reprise effectuee a partir du resultat d''un calcul
precedent.
NON : Il s''agit du premier passage pour ce calcul et il est necessaire
de definir un jeu complet de conditions initiales
OUI : Il s''agit d''une reprise de calcul :
les conditions initiales sont constituees par le dernier pas de
temps du ''FICHIER DU CALCUL PRECEDENT'' du fichier des parametres
utilise pour soumettre le calcul.
Par contre, l''ensemble des donnees du fichier des parametres
peuvent etre redefinies ; ce qui offre la possibilite de changer
par exemple, le pas de temps, le modele de turbulence, le
frottement, d''ajouter ou retirer un traceur ...
De meme, il est necessaire de definir des conditions aux limites
(sous-programme BORD ou valeurs placees dans le fichier des
parametres), qui peuvent egalement etre modifiees.""",
            ang = """Determines whether the computation under way is independent
result or is following an earlier result.
NO: It is the first run for this computation and a whole set of
initial conditions should be defined.
YES: It follows a former computation:
the initial conditions consist in the last time step of the
PREVIOUS COMPUTATION FILE in the steering file used for submitting
the computation.
All the data from the steering file may be defined once again, which
provides an opportunity to change, for example, the time step,
the turbulence model, the friction, to add or remove a tracer...
It is also possible to define new boundary conditions.""",
        ),
    ),
#   -----------------------------------
    COMPUTATION_ENVIRONMENT = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        DICTIONARY = SIMP(statut ='f',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'),
            defaut = 'KHIONE.DICO',
            fr = """DICTIONNAIRE DES MOTS CLES.""",
            ang = """KEY WORD DICTIONARY.""",
        ),
    ),
)
# -----------------------------------------------------------------------
DATA_FILES = PROC(nom= "DATA_FILES",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    GEOMETRY_FILE = SIMP(statut ='f',
#   -----------------------------------
        typ = ('Fichier','All Files (*)'), max='**',
        defaut = '',
        fr = """FICHIER DE GEOMETRIE, IDENTIQUE A CELUI DE TELEMAC-2D""",
        ang = """GEOMETRY FILE IDENTICAL TO THE TELEMAC-2D ONE""",
    ),
#   -----------------------------------
    REFERENCE_FILE = SIMP(statut ='f',
#   -----------------------------------
        typ = ('Fichier','All Files (*)'), max='**',
        defaut = '',
        fr = """NOM DU FICHIER SERVANT A VALIDER LE CALCUL.
SI VALIDATION = OUI, LES RESULTATS DU CALCUL VONT ETRE
COMPAREES AUX VALEURS CONTENUES DANS CE FICHIER.
LA COMPARAISON EST EFFECTUEE PAR LE SOUS-PROGRAMME VALIDA""",
        ang = """NAME OF THE FILE USED TO VALIDATE THE COMPUTATION.
IF VALIDATION = YES, THE RESULTS OF THE COMPUTATION WILL BE
COMPARED WITH THE VALUES OF THIS FILE. THE COMPARISON IS
MADE BY THE SUBROUTINE BIEF\_VALIDA. (NOT IMPLEMENTED YET)""",
    ),
)
# -----------------------------------------------------------------------
RESULTS = PROC(nom= "RESULTS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    RESULTS_FILE = SIMP(statut ='f',
#   -----------------------------------
        typ = ('Fichier','All Files (*)','Sauvegarde'), max='**',
        fr = """NOM DU FICHIER DANS LEQUEL SERONT ECRITS LES RESULTATS AVEC
UNE PERIODICITE DONNEE PAR LE MOT CLE PERIODE DE SORTIE DES GLACES.""",
        ang = """NAME OF THE FILE INTO WICH THE COMPUTATION RESULTS SHALL BE
WRITTEN, THE PERIODICITY BEING GIVEN BY THE KEYWORD
ICE PRINTOUT PERIOD.""",
    ),
#   -----------------------------------
    MASS_BALANCE = SIMP(statut ='f',
#   -----------------------------------
        typ = bool,
        defaut = False,
        fr = """DETERMINE SI OUI OU NON LE BILAN DE MASSE EST REALISE.""",
        ang = """DETERMINES WHETHER A CHECK OF THE MASS-BALANCE OVER THE DOMAIN
IS MADE OR NOT""",
    ),
)
# -----------------------------------------------------------------------
COMPUTATION_ENVIRONMENT = PROC(nom= "COMPUTATION_ENVIRONMENT",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    RESTART = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        PREVIOUS_ICE_COVER_COMPUTATION_FILE = SIMP(statut ='o',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'),
            defaut = '',
            fr = """Nom d''un fichier contenant les resultats d''un calcul de couvert de
glace precedent realise sur le meme maillage et dont le dernier pas de
temps enregistre va fournir les conditions initiales pour une suite de
de calcul.""",
            ang = """Name of a file containing the results of an earlier ice cover
computation which was made on the same mesh. The last recorded time
step will provide the initial conditions for the new computation.""",
        ),
#       -----------------------------------
        PREVIOUS_ICE_COVER_COMPUTATION_FILE_FORMAT = SIMP(statut ='o',
#       -----------------------------------
            typ = 'TXM',
            into = ['SERAFIN?','SERAFIND'],
            defaut = 'SERAFIN?',
            fr = """Format du fichier de resultats du calcul de couvert de glace precedent.
Les valeurs possibles sont :
- SERAFIN : format standard simple precision pour TELEMAC;
- SERAFIND: format standard double precision pour TELEMAC""",
            ang = """Previous ice cover computation results file format.
Possible values are:
- SERAFIN : classical single precision format in TELEMAC;
- SERAFIND: classical double precision format in TELEMAC""",
        ),
#       -----------------------------------
        PREVIOUS_ICE_BLOCKS_COMPUTATION_FILE = SIMP(statut ='o',
#       -----------------------------------
            typ = ('Fichier','All Files (*)'),
            defaut = '',
            fr = """Nom d''un fichier contenant les resultats d''un calcul Lagrangien de
couvert de blocs de glace precedent et dont le dernier pas de
temps enregistre va fournir les conditions initiales pour une suite de
de calcul.""",
            ang = """Name of a file containing the results of ice blocks from an earlier
Lagrangian computation. The last recorded time step will provide the
initial conditions for the new computation.""",
        ),
#       -----------------------------------
        PREVIOUS_ICE_BLOCKS_COMPUTATION_FILE_FORMAT = SIMP(statut ='o',
#       -----------------------------------
            typ = 'TXM',
            into = ['SERAFIN?','SERAFIND'],
            defaut = 'SERAFIN?',
            fr = """Format du fichier de resultats Lagrangien du calcul de couvert
de glace precedent.
Les valeurs possibles sont :
- UNKNOWN : format non-defini simple precision pour TELEMAC;
- UNKNOWND: format non-defini double precision pour TELEMAC""",
            ang = """Previous ice cover blocks computation results file format.
Possible values are:
- UNKNOWN : not-yet-defined single precision format in TELEMAC;
- UNKNOWND: not-yet-defined double precision format in TELEMAC""",
        ),
    ),
#   -----------------------------------
    OUTPUT_FILES = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        RESULTS_FILES = FACT(statut='f',
#       -----------------------------------
#           -----------------------------------
            CLOGGING_RESULTS_FILE = SIMP(statut ='f',
#           -----------------------------------
                typ = ('Fichier','All Files (*)','Sauvegarde'),
                defaut = '',
                fr = """Fichier de resultats de la glace accumulee aux prises d eau.""",
                ang = """ASCII file of results for clogged ice parameters at water intakes.""",
            ),
        ),
    ),
#   -----------------------------------
    INITIALIZATION = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        GLOBAL = FACT(statut='f',
#       -----------------------------------
#           -----------------------------------
            PARALLEL_PROCESSORS = SIMP(statut ='f',
#           -----------------------------------
                typ = 'I',
                defaut = 0,
                fr = """NOMBRE DE PROCESSEURS EN CALCUL PARALLELE
0 : 1 machine, compilation sans bibliotheque de parallelisme
1 : 1 machine, compilation avec bibliotheque de parallelisme
2 : 2 processeurs ou machines en parallele
etc...""",
                ang = """NUMBER OF PROCESSORS FOR PARALLEL PROCESSING
0 : 1 machine, compiling without parallel library
1 : 1 machine, compiling with a parallel library
2 : 2 processors or machines in parallel
etc....""",
            ),
        ),
    ),
)
# -----------------------------------------------------------------------
EQUATIONS__INITIAL_CONDITIONS = PROC(nom= "EQUATIONS__INITIAL_CONDITIONS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    INITIAL_CONDITIONS = SIMP(statut ='f',
#   -----------------------------------
        typ = 'TXM',
        into = ['"WITHOUT ICE COVER"','"CONSTANT ICE COVER"','"SPECIAL"','"PARTICULIERES"','"PARTICULAR"'],
        defaut = 'WITHOUT ICE COVER',
        fr = """Permet de definir les conditions initiales sur
le couvert de glaces
Les valeurs possibles sont :
   - SANS COUVERT DE GLACE.
   - COUVERT DE GLACE CONSTANT.
   - PARTICULIERES. Les conditions initiales sur de couvert de glace
           doivent etre precisees dans le sous-programme CONDIC.""",
        ang = """Makes it possible to define the initial conditions with
ice cover.
The possible values are as follows:
   - WITHOUT ICE COVER.
   - CONSTANT ICE COVER.
   - SPECIAL. The initial conditions with the water depth should be
stated in the CONDIC subroutine.""",
    ),
)
# -----------------------------------------------------------------------
INPUT_OUTPUT__GRAPHICS_AND_LISTING = PROC(nom= "INPUT_OUTPUT__GRAPHICS_AND_LISTING",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    VARIABLES_FOR_GRAPHIC_PRINTOUTS = SIMP(statut ='f',
#   -----------------------------------
        typ = 'TXM', max='**',
        into = ["SOLRAD CLEAR SKY","SOLRAD CLOUDY","NET SOLRAD","EFFECTIVE SOLRAD","EVAPO HEAT FLUX","CONDUC HEAT FLUX","PRECIP HEAT FLUX","FRAZIL THETA0","FRAZIL THETA1","REENTRAINMENT","SETTLING VEL.",""SOLID ICE CONC.,"SOLID ICE THICK.","FRAZIL THICKNESS","UNDER ICE THICK.","ICE VELOCITY U","ICE VELOCITY V","EQUIV. SURFACE","TOP ICE COVER","BOTTOM ICE COVERM","TOTAL ICE THICK.M ","CARACTERISTIQUES","DYNAMIC GROWTH  FRACTION OF AREA"],
        defaut = '',
        fr = """NOMS DES VARIABLES QUE L''UTILISATEUR VEUT ECRIRE DANS
LE FICHIER DES RESULTATS DES GLACES.
CHAQUE VARIABLE EST REPRESENTEE PAR UNE LETTRE.""",
        ang = """NAMES OF VARIABLES THE USER WANTS TO WRITE
INTO THE ICE RESULTS FILE.""",
    ),
#   -----------------------------------
    VARIABLES_TO_BE_PRINTED = SIMP(statut ='o',
#   -----------------------------------
        typ = 'TXM', max='**',
        into = ['TO BE EDITED'],
        defaut = '',
        fr = """MOT NECESSAIRE MAIS QUI NE FAIT RIEN.""",
        ang = """NECESSARY KEYWORD BUT DOES NOT DO MUCH.""",
    ),
#   -----------------------------------
    GRAPHIC_PRINTOUT_PERIOD = SIMP(statut ='f',
#   -----------------------------------
        typ = 'I',
        defaut = [1],
        fr = """Determine la periode en nombre de pas de temps d''impression
des ''VARIABLES POUR LES SORTIES GRAPHIQUES'' (voir ce mot-cle)
dans le FICHIER DES RESULTATS.""",
        ang = """Determines, in number of time steps, the printout period for
the VARIABLES FOR GRAPHIC PRINTOUTS in the RESULTS FILE.""",
    ),
#   -----------------------------------
    LISTING_PRINTOUT_PERIOD = SIMP(statut ='f',
#   -----------------------------------
        typ = 'I',
        defaut = [1],
        fr = """Determine la periode en nombre de pas de temps d''impression
des ''VARIABLES A IMPRIMER'' (voir ce mot-cle) Pour la mise au point,
il faut savoir que la sortie des resultats est effectuee
systematiquement sur le fichier de retour d''execution du code
(actuellement accessible par le menu 3.f de SPF sur IBM, et dans
le fichier !CAS.SORTIE sur station de travail)""",
        ang = """Determines, in number of time steps, the printout period of
the VARIABLES TO BE PRINTED
The results are systematically printed out on the listing file
(file CAS.SORTIE at the workstation).""",
    ),
)
# -----------------------------------------------------------------------
MISCELLANEOUS = PROC(nom= "MISCELLANEOUS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    VALIDATION = SIMP(statut ='f',
#   -----------------------------------
        typ = bool,
        defaut = False,
        fr = """OPTION UTILISEE PRINCIPALEMENT POUR LE DOSSIER DE VALIDATION.
SI CE MOT-CLE VAUT OUI, LES RESULTATS DU CALCUL VONT ALORS ETRE
COMPARES AUX VALEURS DU FICHIER DE REFERENCE.""",
        ang = """THIS OPTION IS PRIMARILY USED FOR THE VALIDATION
DOCUMENTS. IF THIS KEYWORD IS EQUAL TO YES, THE REFERENCE FILE
IS THEN CONSIDERED AS A REFERENCE WHICH THE COMPUTATION IS
GOING TO BE COMPARED WITH.""",
    ),
#   -----------------------------------
    b_VALIDATIONG = BLOC(condition="VALIDATION == True",
#   -----------------------------------
    ),
)
# -----------------------------------------------------------------------
PHYSICS = PROC(nom= "PHYSICS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    AIR_DENSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 1.225,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''AIR.""",
        ang = """SETS THE VALUE OF AIR DENSITY.""",
    ),
#   -----------------------------------
    ICE_DENSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 916.8,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE LA GLACE.""",
        ang = """SETS THE VALUE OF ICE DENSITY.""",
    ),
#   -----------------------------------
    SPECIFIC_HEAT_OF_ICE = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 2.04E+03,
        fr = """FIXE LA VALEUR DE LA CHALEUR SPECIFIQUE DE LA GLACE.""",
        ang = """SETS THE VALUE OF THE SPECIFIC HEAT OF ICE.""",
    ),
#   -----------------------------------
    LATENT_HEAT_OF_ICE = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 3.34E5,
        fr = """FIXE LA VALEUR DE LA CHALEUR LATENTE DE LA GLACE.""",
        ang = """SETS THE VALUE OF THE LATENT HEAT OF ICE.""",
    ),
#   -----------------------------------
    WEATHER	TYPE = SIMP(statut ='f',
#   -----------------------------------
        typ = 'I',
        defaut = 2,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    WATER_DENSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 999.972,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    ICE_DENSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 917.0,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    AIR_DENSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 1.225,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    WATER_SPECIFIC_HEAT = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 4.1855E+03,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    ICE_SPECIFIC_HEAT = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 2.04E+03,
        fr = """FIXE LA VALEUR DE LA MASSE VOLUMIQUE DE L''EAU.""",
        ang = """SETS THE VALUE OF WATER DENSITY.""",
    ),
#   -----------------------------------
    KINEMATIC_WATER_VISCOSITY = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = 1.792e-6,
        fr = """DEFINIT LA VISCOSITE CINEMATIQUE DE L''EAU.
         M/S2""",
        ang = """SPECIFIES THE WATER KINEMATIC VISCOSITY.
         M/S2""",
    ),
)
# -----------------------------------------------------------------------
WAQ_PARAMETERS = PROC(nom= "WAQ_PARAMETERS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    KHIONE_PARAMETERS = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        METEOROLOGY = FACT(statut='f',
#       -----------------------------------
#           -----------------------------------
            AIR_TEMPERATURE = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [20.],
                fr = """en $^{circ}$C, TEMPERATURE DE L AIR
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in $^{circ}$C, AIR TEMPERATURE USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            DEWPOINT_TEMPERATURE = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [0.],
                fr = """en $^{circ}$C, TEMPERATURE DE ROSEE
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in $^{circ}$C, DEWPOINT TEMPERATURE USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            CLOUD_COVER = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [0.],
                fr = """en dixieme, COUVERTURE NUAGEUSE
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in tenth, CLOUD COVER USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            VISIBILITY = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [1.E13],
                fr = """en metres, VISIBILITE
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in meters, VISIBILITY USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            RAIN = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [0.],
                fr = """en metres, PLUIE
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in meters, RAIN USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            WIND_SPEED_AND_DIRECTION = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R', min= 2, max= 2,
                defaut = [0.,0.],
                fr = """en m/s et deg venant du nord tournant dans sens de la montre,
     INTENSITE ET DIRECTION DU VENT
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """en m/s et deg from north, clockwise, WIND SPEED
     AND DIRECTION USED WHEN IT IS NOT ALREADY PROVIDED
     WITHIN ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            WIND_XY_COMPONENTS = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R', min= 2, max= 2,
                defaut = [0.,0.],
                fr = """en m/s, COMPOSANTES X ET Y DU VENT
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in m/s, WIND XY-COMPONENTS USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
#           -----------------------------------
            ATMOSPHERIC_PRESSURE = SIMP(statut ='f',
#           -----------------------------------
                typ = 'R',
                defaut = [0.],
                fr = """en ??, PRESSION ATMOSPHERIQUE
     LORSQUE CELLE-CI N EST PAS DEJA DONNEE
     DANS UN DES FICHIER METEO""",
                ang = """in ??, ATMOSPHERIC PRESSURE USED
     WHEN IT IS NOT ALREADY PROVIDED WITHIN
     ONE OF THE METEO FILES""",
            ),
        ),
    ),
)
# -----------------------------------------------------------------------
EQUATIONS = PROC(nom= "EQUATIONS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    ICE_DYNAMICS = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        INCLUDE_ICE_DYNAMICS = SIMP(statut ='f',
#       -----------------------------------
            typ = bool,
            defaut = [False],
            fr = """ACTIVE LES PROCESSESSUS DE DYNAMIQUE DES GLACES
 DE SURFACES""",
            ang = """SWITCH THE SURFACE ICE DYNAMICS PROCESSES""",
        ),
    ),
)
# -----------------------------------------------------------------------
NUMERICAL_PARAMETERS = PROC(nom= "NUMERICAL_PARAMETERS",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    AUTOMATIC_DIFFERENTIATION = FACT(statut='f',
#   -----------------------------------
#       -----------------------------------
        NUMBER_OF_DERIVATIVES = SIMP(statut ='o',
#       -----------------------------------
            typ = 'I',
            defaut = 0,
            fr = """Definit le nombre de derivees utilisateurs, dans le cadre
de la differentiation algorithmique.""",
            ang = """Defines the number of user derivatives, within the framework
of the algorithmic differentiation.""",
        ),
#       -----------------------------------
        NAMES_OF_DERIVATIVES = SIMP(statut ='o',
#       -----------------------------------
            typ = 'TXM', min= 2, max= 2,
            fr = """Noms des derivees utilisateurs en 32 caracteres,
         16 pour le nom, 16 pour l''unite""",
            ang = """Name of user derivatives in 32 characters,
         16 for the name, 16 for the unit.""",
        ),
    ),
)
# -----------------------------------------------------------------------
SUSPENSION = PROC(nom= "SUSPENSION",op = None,
# -----------------------------------------------------------------------
#   -----------------------------------
    DISPERSION_ALONG_THE_FLOW/FRAZIL = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = [1.E-2],
        fr = """""",
        ang = """""",
    ),
#   -----------------------------------
    DISPERSION_ACROSS_THE_FLOW/FRAZIL = SIMP(statut ='f',
#   -----------------------------------
        typ = 'R',
        defaut = [1.E-2],
        fr = """""",
        ang = """""",
    ),
)
TEXTE_NEW_JDC = "\
"
Ordre_Des_Commandes = (
'INPUT_OUTPUT__FILES',
'INPUT_OUTPUT__INFORMATION',
'DATA_FILES',
'RESULTS',
'COMPUTATION_ENVIRONMENT',
'EQUATIONS__INITIAL_CONDITIONS',
'INPUT_OUTPUT__GRAPHICS_AND_LISTING',
'MISCELLANEOUS',
'PHYSICS',
'WAQ_PARAMETERS',
'EQUATIONS',
'NUMERICAL_PARAMETERS',
'SUSPENSION')
try:
    import TelApy
    source = "eficas"
except Exception as excpt:
    source = "Telemac"
enum = source+'.khione_enum_auto'
dicoCasEn = source+'.khione_dicoCasEnToCata'
dicoCasFr = source+'.khione_dicoCasFrToCata'
