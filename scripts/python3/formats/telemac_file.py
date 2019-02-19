"""
Contains the class TelemacFile
"""
from telapy.api.hermes import HermesFile
from os import path, getcwd
import numpy as np
from scipy.spatial import cKDTree
from matplotlib.tri import Triangulation


class TelemacFile(HermesFile):

    def __init__(self, file_name):

        # Identifying format from file extension if not given
        _, ext = path.splitext(file_name)
        if ext == '.med':
            fformat = 'MED'
        else:
            fformat = 'SERAFIN'
        HermesFile.__init__(self, file_name, fformat)

        self._title = None
        self._nbv1 = None
        self._nbv2 = 0
        self._nvar = None
        self._varnames = None
        self._varunits = None
        self._varnames = None
        self._varunits = None
        self._cdlnames = None
        self._cdlunits = None
        self._iparam = None
        self._datetime = None
        self._nelem3 = None
        self._npoin3 = None
        self._ndp3 = None
        self._nplan = None
        self._nelem2 = None
        self._npoin2 = None
        self._ndp2 = None
        self._meshx = None
        self._meshy = None
        self._varindex = None
        self._ikle3 = None
        self._ikle2 = None
        self._ipob3 = None
        self._ipob2 = None
        self._tags = None
        self._ntimestep = None
        self.tree = None
        self.neighbours = None
        self.edges = None

    @property
    def title(self):
        """
        Returns title value
        """

        if self._title is None:
            self._title = self.get_mesh_title()

        return self._title

    @title.setter
    def title(self, title):
        """ Setting title value """
        self._title = title

    @property
    def nbv1(self):
        """
        Returns nbv1 value
        """
        if self._nbv1 is None:
            self._nbv1 = self.get_data_nvar()

        return self._nbv1

    @nbv1.setter
    def nbv1(self, nbv1):
        """ Setting nbv1 value """
        self._nbv1 = nbv1

    @property
    def nvar(self):
        """
        Returns nvar value
        """
        if self._nvar is None:
            self._nvar = self._nbv1

        return self._nvar

    @nvar.setter
    def nvar(self, value):
        """ Setting nvar value """
        self._nvar = value

    @property
    def varnames(self):
        """
        Returns varnames value
        """
        if self._varnames is None:
            tmp_varnames, tmp_varunits = self.get_data_var_list()
            # Removing spaces at the end of the names/units
            self._varnames = [var.strip() for var in tmp_varnames]
            self._varunits = [var.strip() for var in tmp_varunits]

        return self._varnames

    @varnames.setter
    def varnames(self, value):
        """ Setting varnames value """
        self._varnames = value

    @property
    def varunits(self):
        """
        Returns varnames value
        """
        if self._varunits is None:
            self._varnames, self._varunits = self.get_data_var_list()

        return self._varunits

    @varunits.setter
    def varunits(self, value):
        """ Setting varunits value """
        self._varunits = value

    @property
    def datetime(self):
        """
        Returns datetime value
        """
        if self._datetime is None:
            self._datetime = self.get_mesh_date()

        return self._datetime

    @datetime.setter
    def datetime(self, value):
        """ Setting datetime value """
        self._datetime = value

    @property
    def iparam(self):
        """
        Returns datetime value
        """
        if self._iparam is None:
            self._iparam = [0]*10
            self._iparam[0] = 1
            self._iparam[6] = self.nplan
            self._iparam[7] = self.get_bnd_npoin()
            self._iparam[8] = self.get_mesh_nptir()
            self._iparam[9] = 0 if self.datetime is None else 1

        return self._iparam

    @property
    def nelem3(self):
        """
        Returns datetime value
        """
        if self._nelem3 is None:
            self._nelem3 = self.get_mesh_nelem()

        return self._nelem3

    @property
    def npoin3(self):
        """
        Returns datetime value
        """
        if self._npoin3 is None:
            self._npoin3 = self.get_mesh_npoin()

        return self._npoin3

    @property
    def ndp3(self):
        """
        Returns datetime value
        """
        if self._ndp3 is None:
            self._ndp3 = self.get_mesh_npoin_per_element()

        return self._ndp3

    @property
    def nplan(self):
        """
        Returns datetime value
        """
        if self._nplan is None:
            self._nplan = max(1, self.get_mesh_nplan())

        return self._nplan

    @property
    def nelem2(self):
        """
        Returns datetime value
        """
        if self._nelem2 is None:
            if self.nplan > 1:
                self._nelem2 = self.nelem3//(self._nplan-1)
            else:
                self._nelem2 = self.nelem3

        return self._nelem2

    @property
    def npoin2(self):
        """
        Returns datetime value
        """
        if self._npoin2 is None:
            if self.nplan > 1:
                self._npoin2 = self.npoin3//self.nplan
            else:
                self._npoin2 = self.npoin3

        return self._npoin2

    @property
    def ndp2(self):
        """
        Returns datetime value
        """
        if self._ndp2 is None:
            if self.nplan > 1:
                self._ndp2 = self.ndp3 // 2
            else:
                self._ndp2 = self.ndp3

        return self._ndp2

    @property
    def ikle3(self):
        """
        Returns datetime value
        """
        if self._ikle3 is None:
            self._ikle3 = self.get_mesh_connectivity()

        return self._ikle3

    @property
    def ikle2(self):
        """
        Returns ikle2 value
        """
        if self._ikle2 is None:
            if self.nplan > 1:
                self._ikle2 = np.compress(np.repeat([True, False], self.ndp2),
                                          self.ikle3[0:self.nelem2], axis=1)
            else:
                self._ikle2 = self.ikle3

        return self._ikle2

    @property
    def ipob3(self):
        """
        Returns datetime value
        """
        if self._ipob3 is None:
            self._ipob3 = self.get_bnd_ipobo()

        return self._ipob3

    @property
    def ipob2(self):
        """
        Returns datetime value
        """
        if self._ipob2 is None:
            if self.nplan > 1:
                self._ipob2 = self.ipob3[0:self._npoin2]
            else:
                self._ipob2 = self.ipob3

        return self._ipob2

    @property
    def meshx(self):
        """
        Returns x coordinates value
        """
        if self._meshx is None:
            self._meshx = self.get_mesh_coord(1)

        return self._meshx

    @property
    def meshy(self):
        """
        Returns y coordinates value
        """
        if self._meshy is None:
            self._meshy = self.get_mesh_coord(2)

        return self._meshy

    @property
    def ntimestep(self):
        """
        Returns datetime value
        """
        if self._ntimestep is None:
            self._ntimestep = self.get_data_ntimestep()

        return self._ntimestep

    @property
    def varindex(self):
        """
        Returns y coordinates value
        """
        if self._varindex is None:
            self._varindex = range(self._nvar)

        return self._meshy

    @property
    def tags(self):
        """
        Returns dictonary containing time step info
        """
        if self._tags is None:
            self._tags = {'cores':[], 'times':[]}
            for itime in range(self.ntimestep):
                self._tags['cores'].append(None)
                self._tags['times'].append(self.get_data_time(itime))

            self._tags['times'] = np.asarray(self._tags['times'])

        return self._tags

    def set_kd_tree(self, reset=False):
        """
        Builds a KDTree (impoves search of neighbours)

        @param reset (boolean) Force reset of tree
        """
        if reset or self.tree == None:
            isoxy = np.column_stack((np.sum(self.meshx[self.ikle2],
                                            axis=1)/3.0,
                                     np.sum(self.meshy[self.ikle2],
                                            axis=1)/3.0))
            self.tree = cKDTree(isoxy)

    def set_mpl_tri(self, reset=False):
        """
        Build neighbours from matplotlib

        @param reset (boolean) Force computing neighbours
        """
        if reset or self.neighbours == None or self.edges == None:
            #from matplotlib.tri import Triangulation
            mpltri = Triangulation(self.meshx, self.meshy, self.ikle2)\
                        .get_cpp_triangulation()
            self.neighbours = mpltri.get_neighbors()
            self.edges = mpltri.get_edges()

    def get_variables_at(self, frame, vars_indexes):
        """
        Get values for a given time step and a list of variables

        @param frame (int) Time step to extract
        @param vars_indexes (list) List of variable names

        @return (np.array) array containg the values for each variable
        """
        res = []
        for ivar in vars_indexes:
            var_name = self.varnames[ivar]
            res.append(self.get_data_value(var_name, frame))

        return np.asarray(res)

    def get_values(self, time):
        """
        Get values for all variables for a give time step
        If alter_values were set it applies modification
        """
        res = self.get_variables_at(time, self.varindex)

        return res

    def get_series(self, nodes, vars_indexes=None, showbar=True):
        """
        Return the value for a list of nodes on variables given in vars_indexes
        for each time step

        @param nodes (list) list of nodes for which to extract data
        @param vars_indexes (list) List of variables to extract data for
        @param showbar (boolean) If True display a showbar for the progress

        """
        res = np.zeros((len(vars_indexes), len(nodes),
                        len(self.ntimestep)),
                       dtype=np.float64)
        if vars_indexes is None:
            vars_indexes = self.varindex
        for itime in range(self.ntimestep):
            for ivar_res, ivar in enumerate(self.varindex):
                var_name = self.varnames[ivar]
                z = self.get_data_value(var_name, itime)
                for inode_res, inode in enumerate(nodes):
                    res[ivar_res, inode_res, itime] = z[inode]

        return res
