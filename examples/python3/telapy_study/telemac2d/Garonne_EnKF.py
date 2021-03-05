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

        # Initialization of Discharge Law
        if 'liquid_boundary_file' in kwargs:
            f=open(self.liquid_boundary_file,'r')
            val=[]
            for line in f:
                line = line.strip()
                if len(line) > 0:
                    if line[0] in '0123456789':
                        val.append((float(line.split()[0]),float(line.split()[1])))
            self.q_law = np.array(val)
            f.close()

        self.map_switch_Ks = [self.map_switch[i] for i,id in enumerate(self.ctrl_id) if 'Ks' in id]
        self.map_switch_Q = [self.map_switch[i] for i,id in enumerate(self.ctrl_id) if 'Q' in id]

        self.valid_range_Ks = [self.valid_range[i] for i,id in enumerate(self.ctrl_id) if 'Ks' in id]
        self.valid_range_Q = [self.valid_range[i] for i,id in enumerate(self.ctrl_id) if 'Q' in id]

    def enforce_range(self, x_val):
        """
        Enforce valid ranges on active control parameters and returns modified parameters
            @param x_val (list) inputs
        """

        if not hasattr(self, 'valid_range'):
            return x_val

        def enforce_single(self, pert):
            # Start with Ks
            if sum(self.map_switch_Ks) > 0:
                i = 0
                for num_zone in range(len(self.map_switch_Ks)):
                    if self.map_switch_Ks[num_zone]:
                        pert[i] = min(max(pert[i],self.valid_range_Ks[num_zone][0]),self.valid_range_Ks[num_zone][1])
                        i+=1
                
            # Go on with Q law coefficients
            if sum(self.map_switch_Q) > 0:
                i = sum(self.map_switch_Ks)
                for num_coeff in range(len(self.map_switch_Q)):
                    if self.map_switch_Q[num_coeff]:
                        pert[i] = min(max(pert[i],self.valid_range_Q[num_coeff][0]),self.valid_range_Q[num_coeff][1])
                        i+=1
            
            return pert
            
        if isinstance(x_val,np.ndarray):
            if np.ndim(x_val) > 1:
                for i in range(len(x_val)):
                    x_val[i,:] = enforce_single(self, x_val[i,:])
            else:
                x_val = enforce_single(self, x_val)
        if isinstance(x_val,list):
            x_val = enforce_single(self, x_val)
        return x_val

    def static_ks_dyn_q(self, t2d, x_val, descr=False, validate=False, enforce_range=False):
        """
        Mapper of perturbations for the Garonne basin
        Ks without time dependency on the assimilation window
        Q as an affine transformation of the discharge law at Tonneins
        @param t2d (Telemac2d) instance of Telemac2d
        @param x_val (list) inputs
        @param descr (boolean) if True returns a description string and returns
        @param validate (boolean) if True validate x_val and returns
        """

        if descr:
            return "Garonne.static_ks_dyn_q mapper with switches {}".format(str(self.map_switch))

        def validate_pert(self, pert):
            """
            Validate the contents of a sample perturbation vs the config list
            @param self (mapper) reference to the outer fct in inner fct
            @param pert (list or array) for a single perturbation
            """
            return len(pert) == sum(self.map_switch)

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
            # Perturbations on Strickler - friction coeff at each node ############
            coord_x, coord_y, mesh_tri = t2d.get_mesh()
            if sum(self.map_switch_Ks) > 0:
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
                    if self.map_switch_Ks[num_zone]:
                        val_ks = x_val[sum(self.map_switch_Ks[0:num_zone + 1]) - 1]
                        t2d.set("MODEL.CHESTR", val_ks, i=i_pts)
        # Time dependent perturbation on upstream flow rate #################################
        if sum(self.map_switch_Q) > 0:
            i = sum(self.map_switch_Ks)
            if self.map_switch_Q[0]:
                a_q = x_val[i]
                i += 1
            else:
                a_q = 1.0
            if self.map_switch_Q[1]:
                b_q = x_val[i]
                i += 1
            else:
                b_q = 0.0
            if self.map_switch_Q[2]:
                c_q = x_val[i]
            else:
                c_q = 0.0
            val_q = a_q*(np.interp(at+c_q,self.q_law[:,0],self.q_law[:,1])+b_q)
            t2d.set("MODEL.DEBIT", val_q, i=0)


##############################################
