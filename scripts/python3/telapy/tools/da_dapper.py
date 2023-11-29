# coding: utf-8
"""
Self contained excerpts from DA-DAPPER for data assimilation
============================================================
"""

import time
import numpy as np
import numpy.random as rnd
from numpy import diag, eye, ones, sqrt, zeros
import scipy.linalg as sla
import math
#AP from struct_tools import NicePrint

#QB: for plotting analysis
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

# Dapper tools
# ============

# seeding.py
# ----------

def set_seed(sd="clock"):
    """Essentially `rnd.seed(sd)`, but also returning `sd`.

    The disadvantage of `rnd.seed()` is that it produces a
    RandomState that cannot be represented by a simple seed
    (the mapping seed-->state being non-surjective).
    By contrast, when `sd in [None, "clock"]`, `set_seed` generates
    a seed from the time (in microseconds), which can then be returned.

    If `sd==False`: do nothing.

    Why seed management?
    It enables reproducibility of random experiments.
    Moreover, using the same seed for each method in a comparative experiment
    may yield a form of "Variance reduction", eg. CRN, ref Wikipedia.
    This CRN trick is often handy for speeding-up comparisons
    but should not be relied upon in publications,
    which should simply use converged statistics.

    Why are we using global generator?
    Because that's what we were used to.
    And we're not not worried about thread safety.

    Why is sd=3000 used in many places in DAPPER?
    Coz I like the number. Example use: "André 3000", "I love you 3000".

    Examples
    --------
    As mentioned,`set_seed` works essentially just like `rnd.seed`:
    >>> _ = set_seed(3); x =  rnd.randint(999)
    >>> _ = rnd.seed(3); x == rnd.randint(999)
    True

    But this would not be possible with the standard method:
    >>> sd = set_seed()  # Set by clock
    >>> y =  rnd.randint(999)
    >>> sd = set_seed(sd)  # Use the same seed as previously
    >>> y == rnd.randint(999)
    True

    Using the clock method again, later, we get a different outcome.
    >>> a = set_seed(3); x == rnd.randint(999)
    True
    >>> b = set_seed();  y == rnd.randint(999)
    False
    """
    if (sd is not False) and sd == 0:
        msg = ("Seeding with 0 is not a good idea, because\n"
               "- Might be confused with [None, False].\n"
               "- Sometimes people seed experiment k with seed(k*sd),\n"
               "  which is intended to vary with k, but is 0 ∀k.")
        raise RuntimeError(msg)

    if sd in [None, "clock"]:
        microsec = int(10**6 * time.time())
        MAXSEED = 2**32
        sd = microsec % MAXSEED

    if sd:
        rnd.seed(sd)

    return sd


# stats.py
# --------

def center(E, axis=0, rescale=False):
    """Center ensemble.

    Makes use of `np` features: keepdims and broadcasting.

    Parameters
    ----------
    rescale: bool
        Whether to inflate to compensate for reduction in the expected variance.

    Returns
    -------
    Centered ensemble, and its mean.
    """
    x = np.mean(E, axis=axis, keepdims=True)
    X = E - x

    if rescale:
        N = E.shape[axis]
        X *= np.sqrt(N/(N-1))

    x = x.squeeze()

    return X, x


def mean0(E, axis=0, rescale=True):
    """Center, but only return the anomalies (not the mean)."""
    return center(E, axis=axis, rescale=rescale)[0]


# linalg.py
# ---------

def mrdiv(b, A,
          overwrite_a=False, overwrite_b=False,
          check_finite=True,
          assume_a='gen'):
    """b/A."""
    return sla.solve(A, b.T,
                     overwrite_a=overwrite_a, overwrite_b=overwrite_b,
                     check_finite=check_finite,
                     assume_a=assume_a, transposed=True).T


def mldiv(A, b):
    r"""A\b."""
    return sla.solve(A, b)


def truncate_rank(s, threshold, avoid_pathological):
    """Find `r` such that `s[:r]` contains the threshold proportion of `s`."""
    assert isinstance(threshold, float)
    if threshold == 1.0:
        r = len(s)
    elif threshold < 1.0:
        r = np.sum(np.cumsum(s)/np.sum(s) < threshold)
        r += 1  # Hence the strict inequality above
        if avoid_pathological:
            # If not avoid_pathological, then the last 4 diag. entries of
            # svdi( *tsvd(np.eye(400),0.99) )
            # will be zero. This is probably not intended.
            r += np.sum(np.isclose(s[r-1], s[r:]))
    else:
        raise ValueError
    return r


def tsvd(A, threshold=0.99999, avoid_pathological=True):
    """Compute the truncated svd.

    Also automates 'full_matrices' flag.

    Parameters
    ----------
    avoid_pathological: bool
        Avoid truncating (e.g.) the identity matrix.
        NB: only applies for float threshold.

    threshold: float or int

    - if float, < 1.0 then "rank" = lowest number
      such that the "energy" retained >= threshold
    - if int,  >= 1   then "rank" = threshold
    """
    M, N = A.shape
    full_matrices = False

    if isinstance(threshold, int):
        # Assume specific number is requested
        r = threshold
        assert 1 <= r <= max(M, N)
        if r > min(M, N):
            full_matrices = True
            r = min(M, N)

    U, s, VT = sla.svd(A, full_matrices)

    if isinstance(threshold, float):
        # Assume proportion is requested
        r = truncate_rank(s, threshold, avoid_pathological)

    # Truncate
    U = U[:, :r]
    VT = VT[:r]
    s = s[:r]
    return U, s, VT


def svd0(A, overwrite_a=False, check_finite=True):
    """Similar to Matlab's `svd(A,0)`.

    Compute the

    - full    svd if `nrows > ncols`
    - reduced svd otherwise.

    As in Matlab: `svd(A,0)`,
    except that the input and output are transposed, in keeping with DAPPER convention.
    It contrasts with `scipy.linalg.svd(full_matrice=False)`
    and Matlab's `svd(A,'econ')`, both of which always compute the reduced svd.


    See Also
    --------
    tsvd : rank (and threshold) truncation.
    """
    M, N = A.shape
    if M > N:
        return sla.svd(A, full_matrices=True,
                       overwrite_a=overwrite_a, check_finite=check_finite)
    return sla.svd(A, full_matrices=False,
                   overwrite_a=overwrite_a, check_finite=check_finite)


def pad0(x, N):
    """Pad `x` with zeros so that `len(x)==N`."""
    out = np.zeros(N)
    out[:len(x)] = x
    return out


def svdi(U, s, VT):
    """Reconstruct matrix from `sla.svd` or `tsvd`.

    Examples
    --------
    >>> A = np.arange(12).reshape((3,-1))
    >>> B = svdi(*tsvd(A, 1.0))
    >>> np.allclose(A, B)
    True

    See Also
    --------
    sla.diagsvd
    """
    return (U[:, :len(s)] * s) @ VT


def tinv(A, *kargs, **kwargs):
    """Psuedo-inverse using `tsvd`.

    See Also
    --------
    sla.pinv2.
    """
    U, s, VT = tsvd(A, *kargs, **kwargs)
    return (VT.T * s**(-1.0)) @ U.T


def trank(A, *kargs, **kwargs):
    """Compute rank via `tsvd`, i.e. as "seen" by `tsvd`."""
    return len(tsvd(A, *kargs, **kwargs)[1])


# matrices.py
# -----------

class lazy_property:
    """Lazy evaluation of property.

    Should represent non-mutable data,
    as it replaces itself.

    From https://stackoverflow.com/q/3012421
    """

    def __init__(self, fget):
        self.fget = fget
        self.func_name = fget.__name__

    def __get__(self, obj, cls):
        value = self.fget(obj)
        setattr(obj, self.func_name, value)
        return value


def genOG(M):
    """Generate random orthonormal matrix."""
    # TODO 5: This (using Householder) is (slightly?) wrong,
    # as per section 4 of mezzadri2006generate.
    Q, R = sla.qr(np.random.randn(M, M))
    for i in range(M):
        if R[i, i] < 0:
            Q[:, i] = -Q[:, i]
    return Q


def genOG_modified(M, opts=(0, 1.0)):
    """Do `genOG` with modifications.

    Caution: although 'degree' ∈ (0,1) for all versions,
             they're not supposed going to be strictly equivalent.

    Testing: scripts/sqrt_rotations.py
    """
    # Parse opts
    if not opts:
        # Shot-circuit in case of False or 0
        return np.eye(M)
    elif isinstance(opts, bool) or opts == 1:
        return genOG(M)
    elif isinstance(opts, float):
        ver = 1
        degree = opts
    else:
        ver = opts[0]
        degree = opts[1]

    if ver == 1:
        # Only rotate "once in a while"
        dc = 1/degree  # = "while"
        # Retrieve/store persistent variable
        counter = getattr(genOG_modified, "counter", 0) + 1
        genOG_modified.counter = counter
        # Compute rot or skip
        if np.mod(counter, dc) < 1:
            Q = genOG(M)
        else:
            Q = np.eye(M)
    elif ver == 2:
        # Decompose and reduce angle of (complex) diagonal. Background:
        # https://stackoverflow.com/q/38426349
        # https://en.wikipedia.org/wiki/Orthogonal_matrix
        Q = genOG(M)
        s, U = sla.eig(Q)
        s2 = np.exp(1j*np.angle(s)*degree)  # reduce angles
        Q = mrdiv(U * s2, U)
        Q = Q.real
    elif ver == 3:
        # Reduce Given's rotations in QR algo
        raise NotImplementedError
    elif ver == 4:
        # Introduce correlation between columns of randn(M,M)
        raise NotImplementedError
    elif ver == 5:
        # https://stats.stackexchange.com/q/25552
        raise NotImplementedError
    else:
        raise KeyError
    return Q


# This is actually very cheap compared to genOG,
# so caching doesn't help much.
#AP @functools.lru_cache(maxsize=1)
def basis_beginning_with_ones(ndim):
    """Basis whose first vector is ones(ndim)."""
    e = ones((ndim, 1))
    return sla.svd(e)[0]


def genOG_1(N, opts=()):
    """Random orthonormal mean-preserving matrix.

    Source: ienks code of Sakov/Bocquet.
    """
    V = basis_beginning_with_ones(N)
    if opts == ():
        Q = genOG(N-1)
    else:
        Q = genOG_modified(N-1, opts)
    return V @ sla.block_diag(1, Q) @ V.T


def funm_psd(a, fun, check_finite=False):
    """Matrix function evaluation for pos-sem-def mat.

    Adapted from `sla.funm` doc.

    Example
    -------
    >>> def sqrtm_psd(A):
    ...     return funm_psd(A, sqrt)
    """
    w, v = sla.eigh(a, check_finite=check_finite)
    w = np.maximum(w, 0)
    w = fun(w)
    return (v * w) @ v.T


def chol_reduce(Right):
    """Return rnk-by-ndim R such that `R.T@R - R.T@R ≈ 0`.

    Example
    -------
    >>> from dapper.stats import mean0
    >>> X = mean0(np.random.randn(20, 5), axis=1)
    >>> C = X.T @ X
    >>> # sla.cholesky(C) throws error
    >>> R = chol_reduce(X)
    >>> R.shape[1] == 5
    True
    """
    _, sig, UT = sla.svd(Right, full_matrices=False)
    R = sig[:, None]*UT


class CovMat():
    """Covariance matrix class.

    Main tasks:

    - Unify the covariance representations: full, diagonal, reduced-rank sqrt.
    - Streamline init. and printing.
    - Convenience transformations with caching/memoization.
      This (hiding it internally) would be particularly useful
      if the covariance matrix changes with time (but repeat).
    """

    ##################################
    # Init
    ##################################
    def __init__(self, data, kind='full_or_diag', trunc=1.0):
        """Construct object.

        The covariance (say P) can be input (specified in the following ways):

            kind    | data
            --------|-------------
            'full'  | full M-by-M array (P)
            'diag'  | diagonal of P (assumed diagonal)
            'E'     | ensemble (N-by-M) with sample cov P
            'A'     | as 'E', but pre-centred by mean(E,axis=0)
            'Right' | any R such that P = R.T@R (e.g. weighted form of 'A')
            'Left'  | any L such that P = L@L.T
        """
        # Cascade if's down to 'Right'
        if kind == 'E':
            mu      = np.mean(data, 0)
            data    = data - mu
            kind    = 'A'
        if kind == 'A':
            N       = len(data)
            data    = data / sqrt(N-1)
            kind    = 'Right'
        if kind == 'Left':
            data    = data.T
            kind    = 'Right'
        if kind == 'Right':
            # If a cholesky factor has been input, we will not
            # automatically go for the EVD, seeing as e.g. the
            # diagonal can be computed without it.
            R       = np.atleast_2d(data)
            assert R.ndim == 2
            self._R = R
            self._m = R.shape[1]
        else:
            if kind == 'full_or_diag':
                data = np.atleast_1d(data)
                if data.ndim == 1 and len(data) > 1:
                    kind = 'diag'
                else:
                    kind = 'full'
            if kind == 'full':
                # If full has been imput, then we have memory for an EVD,
                # which will probably be put to use in the DA.
                C           = np.atleast_2d(data)
                assert C.ndim == 2
                self._C     = C
                M           = len(C)
                d, V        = sla.eigh(C)
                d           = CovMat._clip(d)
                rk          = (d > 0).sum()
                d           = d[-rk:][::-1]
                V           = (V.T[-rk:][::-1]).T
                self._assign_EVD(M, rk, d, V)
            elif kind == 'diag':
                # With diagonal input, it would be great to use a sparse
                # (or non-existant) representation of V,
                # but that would require so much other adaption of other code.
                d         = np.atleast_1d(data)
                assert d.ndim == 1
                self.diag = d
                M         = len(d)
                if np.all(d == d[0]):
                    V   = np.eye(M)
                    rk  = M
                else:
                    # Clip and sort diag
                    d   = CovMat._clip(d)
                    idx = np.argsort(d)[::-1]
                    rk  = (d > 0).sum()
                    # Sort d
                    d = d[idx][:rk]
                    # Make rectangular V that un-sorts d
                    V = zeros((M, rk))
                    V[idx[:rk], np.arange(rk)] = 1
                self._assign_EVD(M, rk, d, V)
            elif kind == 'diag_only':
                # With diagonal input, it would be great to use a sparse
                # (or non-existant) representation of V,
                # but that would require so much other adaption of other code.
                d         = np.atleast_1d(data)
                assert d.ndim == 1
                self.diag = d
                M         = len(d)
                if np.all(d == d[0]):
                    V   = zeros((1, 1))
                    rk  = M
                else:
                    # Clip and sort diag
                    d   = CovMat._clip(d)
                    idx = np.argsort(d)[::-1]
                    rk  = (d > 0).sum()
                    # Sort d
                    d = d[idx][:rk]
                    # Make rectangular V that un-sorts d
                    V = zeros((1, 1))
                self._assign_EVD(M, rk, d, V)
            else:
                raise KeyError

        self._kind  = kind
        self._trunc = trunc

    ##################################
    # Protected
    ##################################

    @property
    def M(self):
        """`ndims`"""
        return self._m

    @property
    def kind(self):
        """Form in which matrix was specified."""
        return self._kind

    @property
    def trunc(self):
        """Truncation threshold."""
        return self._trunc

    ##################################
    # "Non-EVD" stuff
    ##################################
    @property
    def full(self):
        """Full covariance matrix"""
        if hasattr(self, '_C'):
            return self._C
        else:
            C = self.Left @ self.Left.T
        self._C = C
        return C

    @lazy_property
    def diag(self):
        """Diagonal of covariance matrix"""
        if hasattr(self, '_C'):
            return np.diag(self._C)
        else:
            return (self.Left**2).sum(axis=1)

    @property
    def Left(self):
        """Left sqrt.

        `L` such that $$ C = L L^T .$$

        Note that `L` is typically rectangular, but not triangular,
        and that its width is somewhere betwen the rank and `M`.
        """
        if hasattr(self, '_R'):
            return self._R.T
        else:
            return self.V * sqrt(self.ews)

    @property
    def Right(self):
        """Right sqrt. Ref `CovMat.Left`."""
        if hasattr(self, '_R'):
            return self._R
        else:
            return self.Left.T

    ##################################
    # EVD stuff
    ##################################
    def _assign_EVD(self, M, rk, d, V):
        self._m   = M
        self._d   = d
        self._V   = V
        self._rk  = rk

    @staticmethod
    def _clip(d):
#AP        return np.where(d < 1e-8*d.max(), 0, d)
        return np.where(d < 1e-18*d.max(), 0, d)

    def _do_EVD(self):
        if not self.has_done_EVD():
            V, s, UT = svd0(self._R)
            M        = UT.shape[1]
            d        = s**2
            d        = CovMat._clip(d)
            rk       = (d > 0).sum()
            d        = d[:rk]
            V        = UT[:rk].T
            self._assign_EVD(M, rk, d, V)

    def has_done_EVD(self):
        """Whether or not eigenvalue decomposition has been done for matrix."""
        return all(key in vars(self) for key in ['_V', '_d', '_rk'])

    @property
    def ews(self):
        """Eigenvalues. Only outputs the positive values (i.e. len(ews)==rk)."""
        self._do_EVD()
        return self._d

    @property
    def V(self):
        """Eigenvectors, output corresponding to ews."""
        self._do_EVD()
        return self._V

    @property
    def rk(self):
        """Rank, i.e. the number of positive eigenvalues."""
        self._do_EVD()
        return self._rk

    ##################################
    # transform_by properties
    ##################################
    def transform_by(self, fun):
        """Generalize scalar functions to covariance matrices (via Taylor expansion)."""
        r = truncate_rank(self.ews, self.trunc, True)
        V = self.V[:, :r]
        w = self.ews[:r]

        return (V * fun(w)) @ V.T

    @lazy_property
    def sym_sqrt(self):
        """S such that C = S@S (and i.e. S is square). Uses trunc-level."""
        return self.transform_by(sqrt)

    @lazy_property
    def sym_sqrt_inv(self):
        """S such that C^{-1} = S@S (and i.e. S is square). Uses trunc-level."""
        return self.transform_by(lambda x: 1/sqrt(x))

    @lazy_property
    def pinv(self):
        """Pseudo-inverse. Uses trunc-level."""
        return self.transform_by(lambda x: 1/x)

    @lazy_property
    def inv(self):
        if self.M != self.rk:
            raise RuntimeError(
                "Matrix is rank deficient, "
                "and cannot be inverted. "
                "Use .tinv() instead?")
        # Temporarily remove any truncation
        tmp = self.trunc
        self._trunc = 1.0
        # Compute and restore truncation level
        Inv = self.pinv
        self._trunc = tmp
        return Inv

    ##################################
    # __repr__
    ##################################
    def __repr__(self):
        s  = "\n    M: " + str(self.M)
        s += "\n kind: " + repr(self.kind)
        s += "\ntrunc: " + str(self.trunc)

        # Rank
        s += "\n   rk: "
        if self.has_done_EVD():
            s += str(self.rk)
        else:
            s += "<=" + str(self.Right.shape[0])

        # Full (as affordable)
        s += "\n full:"
        if hasattr(self, '_C') or np.get_printoptions()['threshold'] > self.M**2:
            # We can afford to compute full matrix
            t = "\n" + str(self.full)
        else:
            # Only compute corners of full matrix
            K  = np.get_printoptions()['edgeitems']
            s += " (only computing/printing corners)"
            if hasattr(self, '_R'):
                U = self.Left[:K, :]  # Upper
                L = self.Left[-K:, :]  # Lower
            else:
                U = self.V[:K, :] * sqrt(self.ews)
                L = self.V[-K:, :] * sqrt(self.ews)

            # Corners
            NW = U@U.T
            NE = U@L.T
            SW = L@U.T
            SE = L@L.T

            # Concatenate corners. Fill "cross" between them with nan's
            N  = np.hstack([NW, np.nan*ones((K, 1)), NE])
            S  = np.hstack([SW, np.nan*ones((K, 1)), SE])
            All = np.vstack([N, np.nan*ones(2*K+1), S])

            with np.printoptions(threshold=0):
                t = "\n" + str(All)

        # Indent all of cov array, and add to s
        s += t.replace("\n", "\n   ")

        # Add diag. Indent array +1 vs cov array
        with np.printoptions(threshold=0):
            s += "\n diag:\n   " + " " + str(self.diag)

        s = "<" + type(self).__name__ + '>' + s.replace("\n", "\n  ")
        return s

# Note: The diagonal representation is NOT memory-efficient.
#
# But there's no simple way of making so, especially since the sparse class
# (which would hold the eigenvectors) is a subclass of the matrix class,
# which interprets * as @, and so, when using this class,
# one would have to be always careful about it
#
# One could try to overload +-@/ (for CovMat),
# but unfortunately there's no right/post-application version of @ and /
# (indeed, how could there be for binary operators?)
# which makes this less interesting.
# Hopefully this restriction is not an issue,
# as diagonal matrices are mainly used for observation error covariance,
# which are usually not infeasibly large.
#
# Another potential solution is to subclass the sparse matrix,
# and revert its operator definitions to that of ndarray.
# and use it for the V (eigenvector) matrix that gets output
# by various fields of CovMat.


# randvars.py
# -----------

#AP class RV(NicePrint):
class RV:
    """Class to represent random variables."""

    #AP printopts = NicePrint.printopts.copy()
    #AP printopts["ordering"] = "linenumber"
    #AP printopts["reverse"] = True

    def __init__(self, M, **kwargs):
        """Initalization arguments:

        - M    <int>     : ndim
        - is0  <bool>    : if True, the random variable is identically 0
        - func <func(N)> : use this sampling function. Example:
                           `RV(M=4,func=lambda N: rand(N,4)`
        - file <str>     : draw from file. Example:
                           `RV(M=4,file=dpr.rc.dirs.data/'tmp.npz')`

        The following kwords (versions) are available,
        but should not be used for anything serious
        (use instead subclasses, like `GaussRV`).

        - icdf <func(x)> : marginal/independent  "inverse transform" sampling.
                           Example: `RV(M=4,icdf = scipy.stats.norm.ppf)`
        - cdf <func(x)>  : as icdf, but with approximate icdf, from interpolation.
                           Example: `RV(M=4,cdf = scipy.stats.norm.cdf)`
        - pdf  <func(x)> : "acceptance-rejection" sampling. Not implemented.
        """
        self.M = M
        for key, value in kwargs.items():
            setattr(self, key, value)

    def sample(self, N):
        if getattr(self, 'is0', False):
            # Identically 0
            E = np.zeros((N, self.M))
        elif hasattr(self, 'func'):
            # Provided by function
            E = self.func(N)
        elif hasattr(self, 'file'):
            # Provided by numpy file with sample
            data   = np.load(self.file)
            sample = data['sample']
            N0     = len(sample)
            if 'w' in data:
                w = data['w']
            else:
                w = np.ones(N0)/N0
            idx = rnd.choice(N0, N, replace=True, p=w)
            E   = sample[idx]
        elif hasattr(self, 'icdf'):
            # Independent "inverse transform" sampling
            icdf = np.vectorize(self.icdf)
            uu   = rnd.rand(N, self.M)
            E    = icdf(uu)
        elif hasattr(self, 'cdf'):
            # Like above, but with inv-cdf approximate, from interpolation
            if not hasattr(self, 'icdf_interp'):
                # Define inverse-cdf
                from scipy.interpolate import interp1d
                from scipy.optimize import fsolve
                cdf    = self.cdf
                Left,  = fsolve(lambda x: cdf(x) - 1e-9, 0.1)  # noqa
                Right, = fsolve(lambda x: cdf(x) - (1-1e-9), 0.1)  # noqa
                xx     = np.linspace(Left, Right, 1001)
                uu     = np.vectorize(cdf)(xx)
                icdf   = interp1d(uu, xx)
                self.icdf_interp = np.vectorize(icdf)
            uu = rnd.rand(N, self.M)
            E  = self.icdf_interp(uu)
        elif hasattr(self, 'pdf'):
            # "acceptance-rejection" sampling
            raise NotImplementedError
        else:
            raise KeyError
        assert self.M == E.shape[1]
        return E


# TODO 4: improve constructor (treatment of arg cases is too fragile).
class RV_with_mean_and_cov(RV):
    """Generic multivariate random variable characterized by mean and cov.

    This class must be subclassed to provide sample(),
    i.e. its main purpose is provide a common convenience constructor.
    """

    def __init__(self, mu=0, C=0, M=None, kind='full_or_diag'):
        """Init allowing for shortcut notation."""
        if isinstance(mu, CovMat):
            raise TypeError("Got a covariance paramter as mu. "
                            + "Use kword syntax (C=...) ?")

        # Set mu
        mu = np.atleast_1d(mu)
        assert mu.ndim == 1
        if len(mu) > 1:
            if M is None:
                M = len(mu)
            else:
                assert len(mu) == M
        else:
            if M is not None:
                mu = np.ones(M)*mu

        # Set C
        if isinstance(C, CovMat):
            if M is None:
                M = C.M
        else:
            if np.isscalar(C) and C == 0:
                pass  # Assign as pure 0!
            else:
                if np.isscalar(C):
                    M = len(mu)
                    C = CovMat(C*np.ones(M), 'diag')
                else:
                    C = CovMat(C, kind=kind)
                    if M is None:
                        M = C.M

        # Validation
        if len(mu) not in (1, M):
            raise TypeError("Inconsistent shapes of (M,mu,C)")
        if M is None:
            raise TypeError("Could not deduce the value of M")
        try:
            if M != C.M:
                raise TypeError("Inconsistent shapes of (M,mu,C)")
        except AttributeError:
            pass

        # Assign
        self.M  = M
        self.mu = mu
        self.C  = C

    def sample(self, N):
        """Sample N realizations. Returns N-by-M (ndim) sample matrix.

        Example
        -------
        >>> plt.scatter(*(UniRV(C=randcov(2)).sample(10**4).T))  # doctest: +SKIP
        """
        if self.C == 0:
            D = np.zeros((N, self.M))
        else:
            D = self._sample(N)
        return self.mu + D

    def _sample(self, N):
        raise NotImplementedError("Must be implemented in subclass")


class GaussRV(RV_with_mean_and_cov):
    """Gaussian (Normal) multivariate random variable."""

    def _sample(self, N):
        R = self.C.Right
        D = rnd.randn(N, len(R)) @ R
        return D


class LaplaceRV(RV_with_mean_and_cov):
    """Laplace (double exponential) multivariate random variable.

    This is an elliptical generalization. Ref:
    Eltoft (2006) "On the Multivariate Laplace Distribution".
    """

    def _sample(self, N):
        R = self.C.Right
        z = rnd.exponential(1, N)
        D = rnd.randn(N, len(R))
        D = z[:, None]*D
        return D @ R / sqrt(2)


class LaplaceParallelRV(RV_with_mean_and_cov):
    """A NON-elliptical multivariate version of Laplace (double exponential) RV."""

    def _sample(self, N):
        # R = self.C.Right   # contour: sheared rectangle
        R = self.C.sym_sqrt  # contour: rotated rectangle
        D = rnd.laplace(0, 1, (N, len(R)))
        return D @ R / sqrt(2)


class StudRV(RV_with_mean_and_cov):
    """Student-t multivariate random variable.

    Assumes the covariance exists,
    which requires degreee-of-freedom (dof) > 1+ndim.
    Also requires that dof be integer,
    since chi2 is sampled via Gaussians.
    """

    def __init__(self, dof, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.dof = dof

    def _sample(self, N):
        R = self.C.Right
        nu = self.dof
        r = nu/np.sum(rnd.randn(N, nu)**2, axis=1)  # InvChi2
        D = sqrt(r)[:, None]*rnd.randn(N, len(R))
        return D @ R * sqrt((nu-2)/nu)


class UniRV(RV_with_mean_and_cov):
    """Uniform multivariate random variable.

    Has an elliptic-shape support.
    Ref: Voelker et al. (2017) "Efficiently sampling
    vectors and coordinates from the n-sphere and n-ball"
    """

    def _sample(self, N):
        R = self.C.Right
        D = rnd.randn(N, len(R))
        r = rnd.rand(N)**(1/len(R)) / np.sqrt(np.sum(D**2, axis=1))
        D = r[:, None]*D
        return D @ R * 2


class UniParallelRV(RV_with_mean_and_cov):
    """Uniform multivariate random variable.

    Has a parallelogram-shaped support, as determined by the cholesky factor
    applied to the (corners of) the hypercube.
    """

    def _sample(self, N):
        R = self.C.Right
        D = rnd.rand(N, len(R))-0.5
        return D @ R * sqrt(12)


# da_methods
# ==========


# ensemble.py
# ----------------------

#AP def EnKF_analysis(E, Eo, hnoise, y, upd_a, stats, kObs):
def EnKF_analysis(E, Y, hnoise, hpert, dY, dy, upd_a, hbht_loc=None, bht_loc=None, stats=None, kObs=None, resdir=None):
    """Perform the EnKF analysis update.

    This implementation includes several flavours and forms,
    specified by `upd_a`.

    Main references: `bib.sakov2008deterministic`,
    `bib.sakov2008implications`, `bib.hoteit2015mitigating`

    Arguments:
    - mandatory:
      E:      control ensemble
      Y:      Hx ens anomalies (N.B. it replaces DAPPER original Eo argument and the Eo-xo computing)
      hnoise: Obs noise std err
      hpert:  Obs perturbation sigma (Relevant only in PertObs upd_a)
      dY:     Ensemble misfit (N.B. it replaces DAPPER y - Eo computing in PertObs upd_a. Not relevant for other upd_a)
      dy:     Mean misfit (N.B. it replaces DAPPER y - xo computing. Not relevant for PertObs upd_a)
      upd_a:  Analysis update method
    - optional:
      hbht_loc: localisation in observation space
      bht_loc:  observation to control localisation
      stats:    statistics trigger
      kObs:     sensitivity to observation estimate trigger

    """
    R     = hnoise.C     # Obs noise cov
    N, Nx = E.shape      # Dimensionality
    N1    = N-1          # Ens size - 1

    mu = np.mean(E, 0)   # Ens mean
    A  = E - mu          # Ens anomalies

    #AP xo = np.mean(Eo, 0)  # Obs ens mean      #AP superseeded by Y argument
    #AP Y  = Eo-xo           # Obs ens anomalies #AP superseeded by Y argument
    #AP dy = y - xo          # Mean "innovation" #AP superseeded by dy argument

    if 'PertObs' in upd_a:
        # Uses classic, perturbed observations (Burgers'98) possibly localised
        C  = Y.T @ Y
        if 'Loc' in upd_a and hbht_loc is not None:
            C *= hbht_loc
        #AP R.full is a heavy operation, too heavy for diagonal R
        if R.kind == 'diag_only':
            C += np.eye(R.M)*R.diag*N1
        else:
            C += R.full*N1
        D  = mean0(hpert.sample(N))
        #AP YC = mrdiv(Y, C)
        YC = mrdiv(Y, C, overwrite_a=True, overwrite_b=True, check_finite=False, assume_a='pos')
        KG = A.T @ YC
        if 'Loc' in upd_a and bht_loc is not None:
            KG *= bht_loc
        if stats:
            HK = Y.T @ YC
        #AP dE = (KG @ (y - D - Eo).T).T #AP superseeded by dY argument
        dE = (KG @ (dY - D).T).T
        E  = E + dE

    elif 'Sqrt' in upd_a:
        # Uses a symmetric square root (ETKF)
        # to deterministically transform the ensemble.

        # The various versions below differ only numerically.
        # EVD is default, but for large N use SVD version.
        if upd_a == 'Sqrt' and N > Nx:
            upd_a = 'Sqrt svd'

        if 'explicit' in upd_a:
            # Not recommended due to numerical costs and instability.
            # Implementation using inv (in ens space)
            if R.kind == 'diag_only':
                Rdiag = R.diag
                Rinvdiag = np.zeros_like(Rdiag)
                for j in range(Rdiag.shape[0]):
                    if Rdiag[j] > 0:
                        Rinvdiag[j] = 1/Rdiag[j]
                Rinv = np.diag(Rinvdiag)
            else:
                Rinv = R.inv
            Pw = sla.inv(Y @ Rinv @ Y.T + N1*eye(N))
            T  = sla.sqrtm(Pw) * sqrt(N1)
            if stats:
                HK = Rinv @ Y.T @ Pw @ Y
            # KG = R.inv @ Y.T @ Pw @ A
        
        elif 'svd' in upd_a:
            # Implementation using svd of Y R^{-1/2}.
            if R.kind == 'diag_only':
                Rdiag = R.diag
                sqrtRinvdiag = np.zeros_like(Rdiag)
                for j in range(Rdiag.shape[0]):
                    if Rdiag[j] > 0:
                        sqrtRinvdiag[j] = 1/math.sqrt(Rdiag[j])
                YsqrtRinvT = np.zeros_like(Y)
                for j in range(Y.shape[0]):
                    YsqrtRinvT[j,:]=Y[j,:]*sqrtRinvdiag[:]
            else:
                YsqrtRinvT = Y @ R.sym_sqrt_inv.T
            V, s, _ = svd0(YsqrtRinvT, overwrite_a=False, check_finite=False)
            d       = pad0(s**2, N) + N1 # On prend s^2 > C'est le carré des valeurs singulières
            dm1 = np.zeros_like(d)
            for j in range(d.shape[0]):
                if d[j] != 0:
                    dm1[j] = 1/d[j]
            dm05 = np.zeros_like(d)
            for j in range(d.shape[0]):
                if d[j] > 0:
                    dm05[j] = 1/math.sqrt(d[j])
            Pw      = (V * dm1) @ V.T
            T       = (V * dm05) @ V.T * sqrt(N1)
            # docs/snippets/trHK.jpg
            if stats:
                trHK    = np.sum((s**2+N1)**(-1.0) * s**2)
        elif 'sS' in upd_a:
            # Same as 'svd', but with slightly different notation
            # (sometimes used by Sakov) using the normalization sqrt(N1).
            if R.kind == 'diag_only':
                Rdiag = R.diag
                sqrtRinvdiag = np.zeros_like(Rdiag)
                for j in range(Rdiag.shape[0]):
                    if Rdiag[j] > 0:
                        sqrtRinvdiag[j] = 1/math.sqrt(Rdiag[j])
                YsqrtRinvT = np.zeros_like(Y)
                for j in range(Y.shape[0]):
                    YsqrtRinvT[j,:]=Y[j,:]*sqrtRinvdiag[:]
            else:
                YsqrtRinvT = Y @ R.sym_sqrt_inv.T
            S       = YsqrtRinvT / sqrt(N1)
            V, s, _ = svd0(S)
            d       = pad0(s**2, N) + 1
            Pw      = (V * d**(-1.0))@V.T / N1  # = G/(N1)
            T       = (V * d**(-0.5))@V.T
            # docs/snippets/trHK.jpg
            if stats:
                trHK    = np.sum((s**2 + 1)**(-1.0)*s**2)
        else:  # 'eig' in upd_a:
            # Implementation using eig. val. decomp.
            if R.kind == 'diag_only':
                Rdiag = R.diag
                Rinvdiag = np.zeros_like(Rdiag)
                for j in range(Rdiag.shape[0]):
                    if Rdiag[j] > 0:
                        Rinvdiag[j] = 1/Rdiag[j]
                RinvYT = Y.T
                for j in range(RinvYT.shape[1]):
                    RinvYT[:,j] = RinvYT[:,j]*Rinvdiag[:]
            else:
                RinvYT = R.inv @ Y.T
            d, V   = sla.eigh(Y @ RinvYT + N1*eye(N))
            T      = V@diag(d**(-0.5))@V.T * sqrt(N1)
            Pw     = V@diag(d**(-1.0))@V.T
            if stats:
                HK     = RinvYT @ (V @ diag(d**(-1)) @ V.T) @ Y
        if R.kind == 'diag_only':
            Rdiag = R.diag
            Rinvdiag = np.zeros_like(Rdiag)
            for j in range(Rdiag.shape[0]):
                if Rdiag[j] > 0:
                    Rinvdiag[j] = 1/Rdiag[j]
            RinvYT = Y.T
            for j in range(RinvYT.shape[1]):
                RinvYT[:,j] = RinvYT[:,j]*Rinvdiag[:]
        else:
            RinvYT = R.inv @ Y.T
        w = dy @ RinvYT @ Pw
        E = mu + w@A + T@A
        
        if 'Sqrt svd' in upd_a:
            fig, axs = plt.subplots(3, 3, figsize=(15, 15), tight_layout=True)
            
            import os
            if resdir is None:
                resdir = os.getcwd()
            im = axs[0,0].matshow(Pw)
            np.save(os.path.join(resdir,'Pw.npy'), Pw)
            axs[0,0].set_title('Pw')
            plt.colorbar(im, ax=axs[0,0])
            
            im = axs[0,1].matshow([w@A])
            np.save(os.path.join(resdir,'w@A.npy'), [w@A])
            axs[0,1].set_title(f'w@A: {w@A}')
            plt.colorbar(im, ax=axs[0,1])
            
            im = axs[0,2].matshow([dy@RinvYT])
            np.save(os.path.join(resdir,'dy@RinvYT.npy'), [dy@RinvYT])
            axs[0,2].set_title('dy@RinvYT')
            plt.colorbar(im, ax=axs[0,2])
            
            im = axs[1,0].matshow(RinvYT)
            np.save(os.path.join(resdir,'RinvYT.npy'), RinvYT)
            axs[1,0].set_title('RinvYT')
            plt.colorbar(im, ax=axs[1,0])
            
            TnA = T@A
            if TnA.ndim == 1:
                im = axs[1,1].matshow([TnA])
                np.save(os.path.join(resdir,'T@A.npy'), [TnA])
            else:
                im = axs[1,1].matshow(TnA)  
                np.save(os.path.join(resdir,'T@A.npy'), TnA)
            axs[1,1].set_title('T@A')
            plt.colorbar(im, ax=axs[1,1])
            
            im = axs[1,2].matshow(T)
            np.save(os.path.join(resdir,'T.npy'), T)
            axs[1,2].set_title('T')
            plt.colorbar(im, ax=axs[1,2])
            
            im = axs[2,0].matshow(YsqrtRinvT)
            np.save(os.path.join(resdir,'YsqrtRinvT.npy'), YsqrtRinvT)
            axs[2,0].set_title('YsqrtRinvT')
            plt.colorbar(im, ax=axs[2,0])
            
            im = axs[2,1].matshow([w])
            np.save(os.path.join(resdir,'w.npy'), [w])
            axs[2,1].set_title('w')
            plt.colorbar(im, ax=axs[2,1])
            
            im = axs[2,2].matshow(E)
            np.save(os.path.join(resdir,'E.npy'), E)
            axs[2,2].set_title('E: xa')
            plt.colorbar(im, ax=axs[2,2])
            
            for axx in axs:
                for ax in axx:
                    ratio = 1.0
                    x_left, x_right = ax.get_xlim()
                    y_low, y_high = ax.get_ylim()
                    ax.set_aspect(abs((x_right-x_left)/(y_low-y_high))*ratio)
            
            fig.suptitle('Method : Dapper SQRT SVD')
            fig.savefig(os.path.join(resdir,'Method_SQRT_SVD.png'), dpi=300)
            plt.close('all')

    elif 'Serial' in upd_a:
        # Observations assimilated one-at-a-time:
        inds = serial_inds(upd_a, y, R, A)
        #  Requires de-correlation:
        dy   = dy @ R.sym_sqrt_inv.T
        Y    = Y  @ R.sym_sqrt_inv.T
        # Enhancement in the nonlinear case:
        # re-compute Y each scalar obs assim.
        # But: little benefit, model costly (?),
        # updates cannot be accumulated on S and T.

        if any(x in upd_a for x in ['Stoch', 'ESOPS', 'Var1']):
            # More details: Misc/Serial_ESOPS.py.
            for i, j in enumerate(inds):

                # Perturbation creation
                if 'ESOPS' in upd_a:
                    # "2nd-O exact perturbation sampling"
                    if i == 0:
                        # Init -- increase nullspace by 1
                        V, s, UT = svd0(A)
                        s[N-2:] = 0
                        A = svdi(V, s, UT)
                        v = V[:, N-2]
                    else:
                        # Orthogonalize v wrt. the new A
                        #
                        # v = Zj - Yj (from paper) requires Y==HX.
                        # Instead: mult` should be c*ones(Nx) so we can
                        # project v into ker(A) such that v@A is null.
                        mult  = (v@A) / (Yj@A) # noqa
                        v     = v - mult[0]*Yj # noqa
                        v    /= sqrt(v@v)
                    Zj  = v*sqrt(N1)  # Standardized perturbation along v
                    Zj *= np.sign(rnd.rand()-0.5)  # Random sign
                else:
                    # The usual stochastic perturbations.
                    Zj = mean0(rnd.randn(N))  # Un-coloured noise
                    if 'Var1' in upd_a:
                        Zj *= sqrt(N/(Zj@Zj))

                # Select j-th obs
                Yj  = Y[:, j]       # [j] obs anomalies
                dyj = dy[j]         # [j] innov mean
                DYj = Zj - Yj       # [j] innov anomalies
                DYj = DYj[:, None]  # Make 2d vertical

                # Kalman gain computation
                C     = Yj@Yj + N1  # Total obs cov
                KGx   = Yj @ A / C  # KG to update state
                KGy   = Yj @ Y / C  # KG to update obs

                # Updates
                A    += DYj * KGx
                mu   += dyj * KGx
                Y    += DYj * KGy
                dy   -= dyj * KGy
            E = mu + A
        else:
            # "Potter scheme", "EnSRF"
            # - EAKF's two-stage "update-regress" form yields
            #   the same *ensemble* as this.
            # - The form below may be derived as "serial ETKF",
            #   but does not yield the same
            #   ensemble as 'Sqrt' (which processes obs as a batch)
            #   -- only the same mean/cov.
            T = eye(N)
            for j in inds:
                Yj = Y[:, j]
                C  = Yj@Yj + N1
                Tj = np.outer(Yj, Yj / (C + sqrt(N1*C)))
                T -= Tj @ T
                Y -= Tj @ Y
            w = dy@Y.T@T/N1
            E = mu + w@A + T@A

    elif 'DEnKF' == upd_a:
        # Uses "Deterministic EnKF" (sakov'08)
        C  = Y.T @ Y
        if R.kind == 'diag_only':
            C += np.eye(R.M)*R.diag*N1
        else:
            C += R.full*N1
        YC = mrdiv(Y, C)
        KG = A.T @ YC
        if stats:
                HK = Y.T @ YC
        E  = E + KG@dy - 0.5*(KG@Y.T).T

    elif 'Persist' in upd_a:
        # Reuse previously computed anomalies (laborie)
        A, mu = center(E)
        C  = Y.T @ Y
        if R.kind == 'diag_only':
            C += np.eye(R.M)*R.diag*N1
        else:
            C += R.full*N1
        YC = mrdiv(Y, C)
        KG = A.T @ YC
        if stats:
                HK = Y.T @ YC
        E = mu + KG@dy + A

    else:
        raise KeyError("No analysis update method found: '" + upd_a + "'.")

    #AP
    if stats and kObs:
        # Diagnostic: relative influence of observations
        if 'trHK' in locals():
            stats.trHK[kObs] = trHK      / hnoise.M
        elif 'HK' in locals():
            stats.trHK[kObs] = HK.trace()/hnoise.M

    return E


def post_process(E, infl, rot):
    """Inflate, Rotate.

    To avoid recomputing/recombining anomalies,
    this should have been inside :func:`EnKF_analysis`

    But it is kept as a separate function

    - for readability;
    - to avoid inflating/rotationg smoothed states (for the :func:`EnKS`).
    """
    do_infl = infl != 1.0 and infl != '-N'

    if do_infl or rot:
        A, mu  = center(E)
        N, Nx  = E.shape
        T      = eye(N)

        if do_infl:
            T = infl * T

        if rot:
            T = genOG_1(N, rot) @ T

        E = mu + T@A
    return E


def add_noise(E, dt, noise, method):
    """Treatment of additive noise for ensembles.

    Refs: `bib.raanes2014ext`
    """
    if noise.C == 0:
        return E

    N, Nx = E.shape
    A, mu = center(E)
    Q12   = noise.C.Left
    Q     = noise.C.full

    def sqrt_core():
        T    = np.nan    # cause error if used
        Qa12 = np.nan    # cause error if used
        A2   = A.copy()  # Instead of using (the implicitly nonlocal) A,
        # which changes A outside as well. NB: This is a bug in Datum!
        if N <= Nx:
            Ainv = tinv(A2.T)
            Qa12 = Ainv@Q12
            T    = funm_psd(eye(N) + dt*(N-1)*(Qa12@Qa12.T), sqrt)
            A2   = T@A2
        else:  # "Left-multiplying" form
            P  = A2.T @ A2 / (N-1)
            L  = funm_psd(eye(Nx) + dt*mrdiv(Q, P), sqrt)
            A2 = A2 @ L.T
        E = mu + A2
        return E, T, Qa12

    if method == 'Stoch':
        # In-place addition works (also) for empty [] noise sample.
        E += sqrt(dt)*noise.sample(N)

    elif method == 'none':
        pass

    elif method == 'Mult-1':
        varE   = np.var(E, axis=0, ddof=1).sum()
        ratio  = (varE + dt*diag(Q).sum())/varE
        E      = mu + sqrt(ratio)*A
        E      = svdi(*tsvd(E, 0.999))  # Explained in Datum

    elif method == 'Mult-M':
        varE   = np.var(E, axis=0)
        ratios = sqrt((varE + dt*diag(Q))/varE)
        E      = mu + A*ratios
        E      = svdi(*tsvd(E, 0.999))  # Explained in Datum

    elif method == 'Sqrt-Core':
        E = sqrt_core()[0]

    elif method == 'Sqrt-Mult-1':
        varE0 = np.var(E, axis=0, ddof=1).sum()
        varE2 = (varE0 + dt*diag(Q).sum())
        E, _, Qa12 = sqrt_core()
        if N <= Nx:
            A, mu   = center(E)
            varE1   = np.var(E, axis=0, ddof=1).sum()
            ratio   = varE2/varE1
            E       = mu + sqrt(ratio)*A
            E       = svdi(*tsvd(E, 0.999))  # Explained in Datum

    elif method == 'Sqrt-Add-Z':
        E, _, Qa12 = sqrt_core()
        if N <= Nx:
            Z  = Q12 - A.T@Qa12
            E += sqrt(dt)*(Z@rnd.randn(Z.shape[1], N)).T

    elif method == 'Sqrt-Dep':
        E, T, Qa12 = sqrt_core()
        if N <= Nx:
            # Q_hat12: reuse svd for both inversion and projection.
            Q_hat12      = A.T @ Qa12
            U, s, VT     = tsvd(Q_hat12, 0.99)
            Q_hat12_inv  = (VT.T * s**(-1.0)) @ U.T
            Q_hat12_proj = VT.T@VT
            rQ = Q12.shape[1]
            # Calc D_til
            Z      = Q12 - Q_hat12
            D_hat  = A.T@(T-eye(N))
            Xi_hat = Q_hat12_inv @ D_hat
            Xi_til = (eye(rQ) - Q_hat12_proj)@rnd.randn(rQ, N)
            D_til  = Z@(Xi_hat + sqrt(dt)*Xi_til)
            E     += D_til.T

    else:
        raise KeyError('No such method')

    return E


def serial_inds(upd_a, y, cvR, A):
    """Get the indices used for serial updating.

    - Default: random ordering
    - if "mono" in `upd_a`: `1, 2, ..., len(y)`
    - if "sorted" in `upd_a`: sort by variance
    """
    if 'mono' in upd_a:
        # Not robust?
        inds = np.arange(len(y))
    elif 'sorted' in upd_a:
        N = len(A)
        dC = cvR.diag
        if np.all(dC == dC[0]):
            # Sort y by P
            dC = np.sum(A*A, 0)/(N-1)
        inds = np.argsort(dC)
    else:  # Default: random ordering
        inds = rnd.permutation(len(y))
    return inds
