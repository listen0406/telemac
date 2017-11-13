#! /usr/bin/python
# -*- coding: utf-8 -*-
"""
    Python wrapper to the Fortran APIs of Telemac 2D

    Author(s): Fabrice Zaoui, Yoann Audouin, Cedric Goeury, Renaud Barate

    Copyright EDF 2016
"""

from __future__ import print_function
import os
import numpy as np
import matplotlib.pyplot as plt
from TelApy.tools.polygon import is_in_polygon
from TelApy.api.api_module import ApiModule


class Artemis(ApiModule):
    """The ArtemisPython class for APIs"""
    _instanciated = False

    def __new__(cls, *args, **kwargs):
        if cls._instanciated:
            raise Exception("a Artemis instance already exists")
        instance = super(Artemis, cls).__new__(cls, *args, **kwargs)
        cls._instanciated = True
        return instance

    def __init__(self, casfile,
                 user_fortran=None,
                 dicofile=None,
                 lang=2, stdout=6,
                 comm=None,
                 recompile=True):
        """
        Constructor for Artemis

        @param casFile Name of the steering file
        @param user_fortran Name of the user Fortran (default=None)
        @param dicofile Path to the dictionary (default=None)
        @param lang Language for ouput (1: French, 2:English) (default=2)
        @param stdout Where to put the listing (default on terminal)
        @param comm MPI communicator (default=None)
        @param recompile If true recompiling the API (default=True)
        """
        if dicofile is None:
            hometel = os.getenv("HOMETEL")
            if hometel is not None:
                default_dicofile = os.path.join(os.getenv("HOMETEL"),
                                                "sources",
                                                "artemis",
                                                "artemis.dico")
            else:
                default_dicofile = 'artemis.dico'
            dicofile = default_dicofile
        super(Artemis, self).__init__("art", casfile, user_fortran,
                                        dicofile, lang, stdout, comm, recompile)

    def __del__(self):
        """
        Destructor
        """
        Artemis._instanciated = False
