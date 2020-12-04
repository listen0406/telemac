#!/usr/bin/env python3
"""
User defined procedures for a specific modelled case
"""
import os
import numpy as np
from shapely.geometry import Point, Polygon


class Garonne:
    """
    User defined procedures for a specific modelled case
    """

    def __init__(self, **kwargs):
        """
        Constructor
        @param kwargs (dict) dynamic keyworded arguments
        """
        # Transform all the keyword pairs into object attributes
        self.__dict__.update(kwargs)

        # Initialization of Strickler zones
        if 'ks_area_file' in kwargs:
            ks_area = np.loadtxt(os.path.realpath(self.ks_area_file))
            x_1 = ks_area[0:314, 1]
            y_1 = ks_area[0:314, 2]
            x_2 = ks_area[314:932, 1]
            y_2 = ks_area[314:932, 2]
            x_3 = ks_area[932:1963, 1]
            y_3 = ks_area[932:1963, 2]
            z_1 = [[x_1[i], y_1[i]] for i, _ in enumerate(x_1)]
            z_2 = [[x_2[i], y_2[i]] for i, _ in enumerate(x_2)]
            z_3 = [[x_3[i], y_3[i]] for i, _ in enumerate(x_3)]
            self.ks_zones = [Polygon(z_1), Polygon(z_2), Polygon(z_3)]

    def buildrestart(self, t2d, descr=False):
        """
        Imposes 4 zones of prescribed Strickler
        Imposes zero U,V everywhere and H zero everywhere but on the upstream b.c. of the main bed
        @param t2d (Telemac2d) instance of Telemac2
        @param descr (boolean) if True returns a description string and returns
        """
        if descr:
            return "Garonne.buildrestart imposes prescribed initial condition for creating a stationnary restart"

        lt = t2d.get('MODEL.LT')
        if lt > 0:
            return

        npoints = t2d.get('MODEL.NPOIN')

        coord_x, coord_y, _ = t2d.get_mesh()
        for i_pts in range(npoints):
            p_xy = Point(coord_x[i_pts], coord_y[i_pts])
            if p_xy.within(self.ks_zones[0]):
                t2d.set("MODEL.CHESTR", 45.0, i=i_pts)  # lit mineur amont
            elif p_xy.within(self.ks_zones[1]):
                t2d.set("MODEL.CHESTR", 38.0, i=i_pts)  # lit mineur milieu
            elif p_xy.within(self.ks_zones[2]):
                t2d.set("MODEL.CHESTR", 40.0, i=i_pts)  # lit mineur aval
            else:
                t2d.set("MODEL.CHESTR", 17.0, i=i_pts)  # lit majeur

        zero_ic = np.zeros([npoints],dtype=np.float64)
        t2d.set_array('MODEL.WATERDEPTH',zero_ic)
        t2d.set_array('MODEL.VELOCITYU', zero_ic)
        t2d.set_array('MODEL.VELOCITYV', zero_ic)
        for i in range(t2d.get('MODEL.NPTFR')):
            nbor = t2d.get('MODEL.NBOR',i=i)
            x_pt = t2d.get('MODEL.X',i=nbor-1)
            y_pt = t2d.get('MODEL.Y',i=nbor-1)
            p_xy = Point(x_pt, y_pt)
            if p_xy.within(self.ks_zones[0]):
                t2d.set('MODEL.WATERDEPTH',1.0,i=nbor-1)
                print('NBOR = {}, X, Y, {}, {}'.format(nbor, x_pt, y_pt))

    def q_ramp(self, t2d, descr=False):
        """
        Imposes a linearly increasing initial discharge
        @param t2d (Telemac2d) instance of Telemac2
        @param descr (boolean) if True returns a description string and returns
        """
        if descr:
            return "Garonne.q_ramp linear discharge increase from {} in {} sec.". \
                format(self.qramp_ini, self.qramp_len)

        lt = t2d.get('MODEL.LT')
        if lt == 0:
            self.tini = t2d.get('MODEL.AT')
            self.qimp = t2d.get('MODEL.DEBIT', i=0)
        rt = t2d.get('MODEL.AT') - self.tini
        if rt > self.qramp_len:
            return
        if rt < self.qramp_len:
            qpre = self.qramp_ini + ((self.qimp - self.qramp_ini) * rt / self.qramp_len)
        elif rt == self.qramp_len:
            qpre = self.qimp
        t2d.set('MODEL.DEBIT', qpre, i=0)

    def static_ks_q(self, t2d, x_val, descr=False, validate=False):
        """
        Mapper of perturbations of Ks and Q for the Garonne basin
        without time dependency
        @param t2d (Telemac2d) instance of Telemac2
        @param x_val (list) inputs
        @param descr (boolean) if True returns a description string and returns
        @param validate (boolean) if True validate x_val and returns
        """

        if descr:
            return "Garonne.static_ks_q mapper with switches {}".format(str(self.map_switch))

        def validate_pert(self, pert):
            """
            Validate the contents of a sample perturbation vs the config list
            @param self (mapper) reference to the outer fct in inner fct
            @param pert (list or array) for a single perturbation
            """
            pcount = 0
            for v in self.map_switch:
                pcount += np.count_nonzero(np.array(self.map_switch[v], dtype=np.bool))
            return len(pert) == pcount

        if validate:
            return validate_pert(self, x_val)

        if x_val is None:
            return

        # Time coordinates for time dependent perturbations
        if t2d.get('MODEL.LT') == 0:
            self.at0 = t2d.get('MODEL.AT')  # Absolute time origin
            self.dt = t2d.get('MODEL.DT')  # Time step duration
        lt = t2d.get('MODEL.LT')  # Current time step
        at = t2d.get('MODEL.AT')  # Current absolute time
        rt = at - self.at0  # Current relative time

        # Time independent perturbations
        if lt == 0:
            i = 0
            # Perturbations on Strickler - friction coeff at each node ############
            coord_x, coord_y, mesh_tri = t2d.get_mesh()
            if len(self.map_switch['Ks']) == 1 and self.map_switch['Ks'][0]:
                val_ks = x_val[i]
                for i_pts in range(t2d.get('MODEL.NPOIN')):
                    t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
                i += 1
            elif len(self.map_switch['Ks']) > 1 and sum(self.map_switch['Ks']) > 0:
                for i_pts in range(t2d.get('MODEL.NPOIN')):
                    p_xy = Point(coord_x[i_pts], coord_y[i_pts])
                    if p_xy.within(self.ks_zones[0]):
                        num_zone = 1  # lit mineur amont
                    elif p_xy.within(self.ks_zones[1]):
                        num_zone = 2  # lit mineur milieu
                    elif p_xy.within(self.ks_zones[2]):
                        num_zone = 3  # lit mineur aval
                    else:
                        num_zone = 0  # lit majeur
                    if self.map_switch['Ks'][num_zone]:
                        val_ks = x_val[sum(self.map_switch['Ks'][0:num_zone + 1]) - 1]
                        t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
                i += sum(self.map_switch['Ks'])

            # Perturbation on upstream flow rate #################################
            if self.map_switch['Q']:
                val_q = x_val[i]
                t2d.set("MODEL.DEBIT", val_q, i=0)


##############################################

if __name__ == '__main__':
    main()
