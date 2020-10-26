r"""@author Christophe Coulet

    @history 27/06/2017 -- Christophe Coulet:
            Creation of parser of XCAS file
            Return the list of Mascaret Input File

    @history 20/07/2017 -- Christophe Coulet:
            Rename the parser which become parserMascaret
            Adding capabilities to read Opthyca and Rubens results


    @brief
"""
# _____             ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import xml.etree.ElementTree as ET
from os import path
import re
import shutil
from collections import OrderedDict
# ~~> dependencies towards other pytel/modules
from config import CFGS
from execution.telemac_cas import TelemacCas
from utils.exceptions import TelemacException
from utils.files import is_newer

def convert_text(text):
    """
    Convert text from xml (key values) in python type according to regex

    @param text (str) text to convert
    """

    int_ex = re.compile("[-]?[0-9]+")
    real_ex = re.compile("[-]?[0-9]*.[0-9]*")

    if text.lower() == 'true':
        return True
    if text.lower() == 'false':
        return False
    if int_ex.fullmatch(text):
        return int(text)
    if real_ex.fullmatch(text):
        return float(text)

    return text

class MascaretCas():
    """
    Class to hanlde a Mascaret steering file
    """
    def __init__(self, file_name, check_files=True):
        """
        Init of the class

        @param file_name (string) Name of the steering file
        @param access (string) r (read) or w (write)
        @param check_files (bool) If true checking that input files exist
        """
        self.file_name = file_name
        if not path.exists(file_name):
            raise TelemacException(
                "File does not exists:\n{}".format(file_name))

        self.in_files = OrderedDict()
        self.out_files = OrderedDict()
        self.check_files = check_files

        # Reading data from file
        self._parse_cas()
        # Identify input and ouput files
        self._set_io_files()

    def _parse_cas(self):
        """
        parsing xml file
        """
        tree = ET.parse(self.file_name)
        root = tree.getroot()
        self.root = root[0]

    def _set_io_files(self):
        """
        defining input and output files
        """
        in_files = [
            ('xcas', 'parametresGeneraux/fichMotsCles'),
            ('geo', 'parametresGeometrieReseau/geometrie/fichier'),
            ('loi', 'parametresLoisHydrauliques/lois/structureParametresLoi/donnees/fichier'),
            ('lig', 'parametresConditionsInitiales/ligneEau/fichLigEau'),
            ('casier', 'parametresCasier/fichierGeomCasiers'),
            ('tracer_conc', 'parametresTraceur/parametresConcentrationsInitialesTraceur/fichConcInit'),
            ('tracer_parphy', 'parametresTraceur/parametresNumeriquesQualiteEau/fichParamPhysiqueTracer'),
            ('tracer_meteo', 'parametresTraceur/parametresNumeriquesQualiteEau/fichMeteoTracer'),
            ('tracer_loi', 'parametresTraceur/parametresLoisTraceur/loisTracer/structureSParametresLoiTraceur/fichier'),
            ('', 'parametresGeneraux/fichierMotCleCourlis'),
            ]

        for ftype, key in in_files:
            val = self.get(key)
            if val is not None:
                if isinstance(val, list):
                    for ffile in val:
                        self.in_files[ffile] = ftype
                else:
                    self.in_files[val] = ftype

        out_files = [
            ('listing', 'parametresImpressionResultats/listing/fichListing'),
            ('listing_casier', 'parametresImpressionResultats/casier/listingCasier'),
            ('listing_liaison', 'parametresImpressionResultats/casier/listingLiaison'),
            ('res', 'parametresImpressionResultats/resultats/fichResultat'),
            ('res_casier', 'parametresImpressionResultats/casier/resultatCasier'),
            ('res_liaison', 'parametresImpressionResultats/casier/resultatLiaison'),
           # ('', 'parametresImpressionResultats/fichReprise/fichRepriseEcr'),
            ('tracer_listing', 'parametresTraceur/parametresImpressionTraceur/fichListTracer'),
            ('tracer_res', 'parametresTraceur/parametresImpressionTraceur/fichResultTracer'),
            ]
        for ftype, key in out_files:
            val = self.get(key)
            if val is not None:
                if isinstance(val, list):
                    for ffile in val:
                        self.out_files[ffile] = ftype
                else:
                    self.out_files[val] = ftype

        # Handle courlis
        val = self.get('parametresGeneraux/optionCourlis')
        if val is not None:
            casfile = self.get('parametresGeneraux/fichierMotCleCourlis')
            dicofile = path.join(CFGS.get_root(), "sources", "mascaret", "data",
                                 "dico_Courlis.txt")

            cas = TelemacCas(casfile, dicofile)
            geo_courlis = cas.get('FICHIER DE GEOMETRIE COURLIS')
            self.in_files[geo_courlis] = ''

            # TODO: Add outputfiles as well

        if self.check_files:
            for ffile in self.in_files:
                if not path.exists(ffile):
                    raise TelemacException(
                        "The file {} does not exists".format(ffile))


    def get(self, key, convert=True):
        """
        Get value of path in xml

        @param key (str) path in the xml (use separator /)
        @param convert (bool) If True value will be converted according to a
        regex (see convert_text for more info)

        @retunr (list/int/bool/string/float) If the value as more than one item
        a list is returned
        """
        vals = self.root
        cumul_key = ''
        for item in key.split('/'):
            cumul_key += '/' + item
            if isinstance(vals, list):
                new_vals = []
                for val in vals:
                    new_val = val.findall(item)
                    if new_val == []:
                        return None
                    new_vals.extend(new_val)
                vals = new_vals
            else:
                vals = vals.findall(item)
                if vals == []:
                    return None

        if convert:
            if len(vals) == 1:
                return convert_text(vals[0].text)

            return [convert_text(val.text) for val in vals]

        if len(vals) == 1:
            return vals[0].text

        return [val.text for val in vals]

    def copy_cas_files(self, dir_path, verbose=False, copy_cas_file=True):
        """
        Will copy all input files and the steering file into a directory

        @param dir_path (str) Directory in which to copy the files
        @param verbose (bool) If true makes a print for each copy
        @param copy_cas_file (boole) If True also copies the steering file
        """
        if not path.exists(dir_path):
            raise TelemacException(
                self, "Copy dir does not exists:\n"+dir_path)

        # Copying input_files
        for ffile, ftype in self.in_files.items():
            if ftype == 'xcas':
                continue
            src = path.join(path.dirname(self.file_name), ffile)
            dest = path.join(dir_path, ffile)

            if is_newer(dest, src):
                shutil.copy2(src, dest)
                if verbose:
                    print("Copying {} -> {}".format(ffile, dir_path))

        if copy_cas_file:
            # Copying steering file
            src = self.file_name
            dest = path.join(dir_path, path.basename(self.file_name))
            if is_newer(dest, src):
                shutil.copy2(src, dest)
                if verbose:
                    print("Copying {} -> {}".format(src, dir_path))
