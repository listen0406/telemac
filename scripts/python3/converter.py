#!/usr/bin/env python3
"""@author TELEMAC-MASCARET Consortium

   @brief Run a converions of mesh files using stbtel
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
from argparse import ArgumentParser
from data_manip.conversion.convert_ecmwf import ecmwf2srf, ecmwf2srf_parser
from data_manip.conversion.convert_gebco import gebco2srf, gebco2srf_parser
from data_manip.conversion.convert_hycom import hycom2srf, hycom2srf_parser
from data_manip.conversion.convert_kenue import kenue2shp, kenue2shp_parser
from data_manip.conversion.dat2vtu import convert_drogues_file_to_vtu, \
                                          dat2vtu_parser
from data_manip.conversion.stbtel_converter import run_converter, \
                                                   stbtel_converter_parser
from pretel.generate_atm import generate_atm, generate_atm_parser
from pretel.convert_to_bnd import generate_bnd, generate_bnd_parser
from pretel.stbtel_refine import run_refine, stbtel_refine_parser

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Yoann Audouin"
__date__ = "$21-Sep-2012 16:51:09$"

def print_actions_help():
    """ Print help for the list of actions """
    print(\
'''\n
Tools for handling SELAFIN files and TELEMAC binary related in python\n
Possible actions:\n
    refine     Refinment of the mesh using stbtel
    srf2med    Conversion from serafin (single or double precision) to MED
    srf2vtk    Conversion from serafin (single or double precision) to VTK
    med2srf    Conversion from MED to serafin single precision
    med2srfd    Conversion from MED to serafin double precision
    ecmwf2srf  Extracting ECMWF data into a serafin-format file
    gebco2srf  Extracting GEBCO data into a serafin-format file
    hycom2srf  Extracting HYCOM data into a serafin-format file
    kenue2shp  Convert a Kenue file into a shapefile
    dat2vtu    Convert a drogues file (output of telemac)
               into a VTU file (Paraview)
    generate_atm  Map weather type data (varying in space and time) contained
                 into a SELAFIN, onto a SELAFIN file of your choosing
                 (your MESH).
    generate_bnd  A script to map 2D or 3D outter model results, stored as
                 SELAFIN files, onto the spatially and time varying boundary of
                 a spatially contained SELAFIN file of your choosing (your
                 MESH).
    jcope22srf  ???
    convertToINI    ???
    convertToSPE    ???
    convertToSPG    ???
    runKenue    ???
    ''')

def main():
    """
    Main function of the converter
    """

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads config file ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nInterpreting command line options\n'+'~'*72+'\n')
    action = sys.argv[1]

    parser = ArgumentParser()
    parser.add_argument("code", default=None, \
            choices=['refine',
                     'srf2med',
                     'srf2vtk',
                     'med2srf',
                     'med2srfd',
                     'ecmwf2srf',
                     'gebco2srf',
                     'hycom2srf',
                     'jcope22srf',
                     'kenue2shp',
                     'generate_atm',
                     'generate_bnd',
                     'dat2vtu',
                    ])

    if action == "ecmwf2srf":
        parser = ecmwf2srf_parser(parser)
    elif action == "gebco2srf":
        parser = gebco2srf_parser(parser)
    elif action == "hycom2srf":
        parser = hycom2srf_parser(parser)
    elif action == "kenue2shp":
        parser = kenue2shp_parser(parser)
    elif action == "dat2vtu":
        parser = dat2vtu_parser(parser)
    elif action == "generate_atm":
        parser = generate_atm_parser(parser)
    elif action == "generate_bnd":
        parser = generate_bnd_parser(parser)
    elif action in ['srf2med', 'srf2vtk', 'med2srf', 'med2srfd']:
        parser = stbtel_converter_parser(parser)
    elif action == "refine":
        parser = stbtel_refine_parser(parser)
    else:
        print_actions_help()
        sys.exit(1)

    options = parser.parse_args()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Reads code name ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    code_name = options.code

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
    if code_name == 'ecmwf2srf':
        ecmwf2srf(options.tfrom, options.tstop, options.blcorner,
                  options.trcorner, options.dataset, options.stream,
                  options.root_name)
    elif code_name == 'gebco2srf':
        gebco2srf(options.gebco_file, options.abval, options.beval,
                  options.axp, options.sph2ll, options.ll2sph,
                  options.ll2utm, options.utm2ll)
    elif code_name == 'hycom2srf':
        hycom2srf(options.tfrom, options.tstop, options.blcorner,
                  options.trcorner, options.root_name, options.t2d)
    elif code_name == 'kenue2shp':
        kenue2shp(options.args)
    elif code_name == 'dat2vtu':
        convert_drogues_file_to_vtu(options.drogues_file, options.vtu_file)
    elif code_name == 'generate_atm':
        generate_atm(options.geo_file, options.slf_file, options.atm_file,
                     options.ll2utm)
    elif code_name == 'generate_bnd':
        generate_bnd(options.cli_file, options.geo_file, options.slf_file,
                     options.bnd_file,
                     options.varnames.split(";"),
                     options.varunits.split(";"))
    elif code_name in ['srf2med', 'srf2vtk', 'med2srf', 'med2srfd']:
        run_converter(code_name, options.input_file, options.output_file,
                      options.root_dir, options.bnd_file, options.log_file,
                      options.ndomains, options.srf_bnd, options.debug)
    elif code_name == "refine":
        run_refine(options.input_file, options.output_file, options.root_dir,
                   options.bnd_file)
    else:
        print_actions_help()

# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<
# ~~~~ Jenkins' success message ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    print('\n\nMy work is done\n\n')

    sys.exit(0)

if __name__ == "__main__":
    main()
