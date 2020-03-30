
"""
Validation script for pluie
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 4
        self.tags = ['fv','telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # 2% slope
        self.add_study('vnv_1',
                       'telemac2d',
                       't2d_rain_runoff.cas')


        # 2% slope parallel
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_2',
                       'telemac2d',
                       't2d_rain_runoff_par.cas',
                       cas=cas)

        # 5% slope
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_5p.slf')

        self.add_study('vnv_3',
                       'telemac2d',
                       't2d_rain_runoff_5p.cas',
                       cas=cas)

        # 5% slope parallel
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_5p.slf')
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_4',
                       'telemac2d',
                       't2d_rain_runoff_5p_par.cas',
                       cas=cas)

        # 25% slope
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_25p.slf')

        self.add_study('vnv_5',
                       'telemac2d',
                       't2d_rain_runoff_25p.cas',
                       cas=cas)

        # 25% slope parallel
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_25p.slf')
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_6',
                       'telemac2d',
                       't2d_rain_runoff_25p_par.cas',
                       cas=cas)

        # 2% slope classical reconstruction
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('OPTION OF THE HYDROSTATIC RECONSTRUCTION', 1)

        self.add_study('vnv_7',
                       'telemac2d',
                       't2d_rain_runoff_2p_cr.cas',
                       cas=cas)

        # 5% slope classical reconstruction
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_5p.slf')
        cas.set('OPTION OF THE HYDROSTATIC RECONSTRUCTION', 1)

        self.add_study('vnv_8',
                       'telemac2d',
                       't2d_rain_runoff_5p_cr.cas',
                       cas=cas)

        # 25% slope parallel classical
        cas = TelemacCas('t2d_rain_runoff.cas', get_dico('telemac2d'))
        cas.set('GEOMETRY FILE', 'geo_flume_25p.slf')
        cas.set('OPTION OF THE HYDROSTATIC RECONSTRUCTION', 1)

        self.add_study('vnv_9',
                       'telemac2d',
                       't2d_rain_runoff_25p_cr.cas',
                       cas=cas)
        del cas


    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison with reference file
        self.check_epsilons('vnv_1:T2DRES',
                            'f2d_rain_runoff_2p.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_1:T2DRES',
                            'vnv_2:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_3:T2DRES',
                            'f2d_rain_runoff_5p.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_3:T2DRES',
                            'vnv_4:T2DRES',
                            eps=[1.E-15])

        # Comparison with reference file
        self.check_epsilons('vnv_5:T2DRES',
                            'f2d_rain_runoff_25p.slf',
                            eps=[1.E-15])

        # Comparison seq/par.
        self.check_epsilons('vnv_5:T2DRES',
                            'vnv_6:T2DRES',
                            eps=[1.E-15])

    def _post(self):
        """
        Post-treatment processes
        """
