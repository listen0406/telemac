#!/usr/bin/env python3
"""
User defined procedures for a specific modelled case
"""

class Channel:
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

    def static_ks(self, t2d, x_val, descr=False, validate=False):
        """
        Mapper of perturbations of Ks for the rectangular Channel
        without time dependency on the assimilation window
        @param t2d (Telemac2d) instance of Telemac2D
        @param x_val (list) inputs
        @param descr (boolean) if True returns a description string and returns
        @param validate (boolean) if True validate x_val and returns
        """

        if descr:
            return "Channel.static_ks mapper"

        def validate_pert(self, pert):
            """
            Validate the contents of a sample perturbation vs the config list
            @param self (mapper) reference to the outer fct in inner fct
            @param pert (list or array) for a single perturbation
            """
            return len(pert) == 1

        if validate:
            return validate_pert(self, x_val)

        if x_val is None:
            return

        # Time coordinates for time dependent perturbations
        lt = t2d.get('MODEL.LT')  # Current time step
        # Time independent perturbations
        if lt == 0:
            # Perturbations on Strickler - friction coeff at each node ############
            for i_pts in range(t2d.get('MODEL.NPOIN')):
                t2d.set("MODEL.CHESTR", x_val[0], i=i_pts)

##############################################
