# coding: utf-8
"""
Gaussian process and Karhunen-Loeve decomposition inspired to batman gp_sampler
===============================================================================
"""

import matplotlib.pyplot as plt
import numpy as np
from sklearn.gaussian_process import GaussianProcessRegressor
from sklearn.gaussian_process import kernels
from sklearn.decomposition import PCA

class GpKL:
    """
    Karhunen-Loeve decomposition of a sample of a Gaussian process
    """

    def __init__(self,
                 time_range,          # (ini, end) in seconds
                 sampling_step=900,   # in seconds
                 matern_scale=43200,  # Time correlation of the G.P.
                 matern_nu=1.5,       # Differentiability of the kernel
                 n_modes=None,        # Number of modes (inout)
                 var_threshold=None,  # Fraction of explained variance (inout)
                 random_seed=6012001  # Seed for Gp generator
                 ):
        """
        Constructor of Gp and its Karhunen Loeve decomposition.
        @param time_range (2-tuple of int or float) time range (ini, end) in sec. since the study ref date
        @param sampling_step (int or float) frequency in sec. of the time nodes of the gaussian process [default 900]
        @param matern_scale (int or float) Matern scale length in sec. [default 12 hours=43200]
        @param matern_nu (float) Matern exponent. Only np.Inf, 0.5, 1.5, 2.5 allowed [default 1.5]
        @param n_modes (int) number of kept PCA directions. Mutually exclusive with var_threshold
        @param var_threshold (float) required fraction of explained variance by PCA in (0.,1.). Mutually exclusive with n_modes
        @param random_seed(int) seed for random generators in the gaussian process sampler and in the PCA [default constant]
        """
        
        # Sanity checks
        if not isinstance(time_range, tuple) and not isinstance(time_range, list):
            raise ValueError("time_range argument has to be a tuple or list of len=2")
        if len(time_range) != 2:
            raise ValueError("time_range argument has to be a tuple or list of len=2")
        if not n_modes and not var_threshold:
            raise ValueError("At least one between n_modes and var_threshold has to be in input")
        if n_modes and var_threshold:
            raise ValueError("At most one between n_modes and var_threshold has to be in input")
        if n_modes and n_modes <1:
            raise ValueError("n_modes has to be an integer >=1")
        if var_threshold and (var_threshold < 0. or var_threshold > 1.):
            raise ValueError("var_threshold has to be a fraction in [0.,1.]")
        if matern_nu not in [np.Inf, 0.5, 1.5, 2.5]:
            raise ValueError("matern_nu can only be chosen in [numpy.Inf, 0.5, 1.5, 2.5]")

        # Time abscissa creation
        self.tmin = time_range[0]
        self.tmax = time_range[1]
        self.tstep = float(sampling_step)
        self.t_nodes = np.arange(self.tmin, self.tmax+self.tstep, self.tstep)
        self.n_nodes = len(self.t_nodes)
        self.matern_scale = matern_scale
        self.matern_nu = matern_nu
        self.random_seed = random_seed
        self.kernel = kernels.Matern(self.matern_scale, nu=self.matern_nu)
        self.sample_size = 10000
        gp = GaussianProcessRegressor(kernel=self.kernel)
        sample_y = gp.sample_y(self.t_nodes.reshape(-1,1),
                               self.sample_size,
                               random_state=self.random_seed).T
        pca_components = n_modes if n_modes else var_threshold
        self.pca = PCA(pca_components, random_state=self.random_seed)
        self.pca.fit(sample_y)
        self.n_modes = self.pca.n_components_
        self.var_threshold = np.sum(self.pca.explained_variance_ratio_)

        
    def __repr__(self):
        """
        Summary of Gp and its Karhunen Loeve decomposition.
        """
        summary = ("GpKL:\n"
                   "- Time range = ({}, {})\n"
                   "- Number of time nodes = {}\n"
                   "- Kernel = {}\n"
                   "- Learning sample size = {}\n"
                   "- Number of modes = {}\n"
                   "- Threshold for the KLd = {}")

        format_ = [self.tmin, self.tmax, self.n_nodes, self.kernel, self.sample_size,
                   self.n_modes, self.var_threshold]

        return summary.format(*format_)

    
    def store_modes(self, file):
        """
        Store the basis of the modes in a numpy file
        @param file (filename) output .npy file
        """
        np.save(file,np.vstack((self.t_nodes,self.pca.components_)))
        

    def full2reduced(self,full):
        """
        Represents an unevenly sampled signal of the full space on a the truncated KLd
        @param full (numpy.array) time series of the full signal. Time in column 0, value in column 1
        """

        full_on_nodes = np.interp(self.t_nodes,full[:,0],full[:,1])
        reduced_coeffs = self.pca.transform(full_on_nodes.reshape(1,-1))
        return reduced_coeffs[0]

    
    def reduced2full(self,reduced):
        """
        Reconstruct a set of full signals from a set of coefficients 
        @param reduced (numpy.array) single set or ensemble set of modes coefficients
        """
        if reduced.ndim == 1:
            if reduced.size != self.n_modes:
                raise ValueError("Number of coefficients not coeherent with number of modes")
            return self.pca.inverse_transform(reduced.reshape(1,-1))
        else:
            if reduced.shape[1] != self.n_modes:
                raise ValueError("Number of coefficients not coeherent with number of modes")
            return self.pca.inverse_transform(reduced)
