"""
Strucuture for a Telemac study
"""
import numpy as np
from telapy.api.t2d import Telemac2d
from mpi4py import MPI
import telapy.tools.polygon as polygon


class StudyTelemac2D(object):

    def __init__(self, studyFiles, tps_obs, poly_obs=None):
        # creation of the telemac instance with compilation of the user fortran
        self.t2d = Telemac2d(studyFiles['t2d.cas'],
                             user_fortran=studyFiles['t2d.f'],
                             comm=MPI.COMM_WORLD)
        # Telemac Steering file reading
        self.t2d.set_case()
        self.tps_obs = tps_obs
        # This is the initialization part
        self.t2d.init_state_default()
        self.initial_state = self.t2d.get_state()
        self.npoin = self.t2d.get('MODEL.NPOIN')
        self.final_time = self.t2d.get("MODEL.NTIMESTEPS")
        # Initialization of the observation part
        self.point_obs = []
        if poly_obs is not None:
            for i in range(self.npoin):
                if polygon.is_in_polygon(self.t2d.get('MODEL.X', i),
                                         self.t2d.get('MODEL.Y', i), poly_obs):
                    self.point_obs.append(i)

    def run_telemac_case(self, finalize=False):
        self.t2d.set_state(self.initial_state[0][:],
                           self.initial_state[1][:],
                           self.initial_state[2][:])
        self.t2d.set("MODEL.NTIMESTEPS", self.final_time)
        self.t2d.run_all_time_steps()
        if finalize is True:
            self.t2d.finalize()
            del self.t2d

    def run_telemac_case_t1_to_t2(self, t_deb, t_fin, finalize=False):
        for _ in range(t_deb, t_fin):
            self.t2d.run_one_time_step()
        if finalize is True:
            self.t2d.finalize()
            del self.t2d

    def run_and_record_state_new(self, x):
        lt = 0
        at = 0.0
        # Change the Strickler coefficient in all domain
        for i in range(self.npoin):
            self.t2d.set('MODEL.CHESTR', x, i)
        self.t2d.set_state(self.initial_state[0][:],
                           self.initial_state[1][:],
                           self.initial_state[2][:])
        self.t2d.set("MODEL.LT", lt)
        self.t2d.set("MODEL.AT", at)
        self.t2d.set("MODEL.COMPLEO", lt)
        self.t2d.set("MODEL.NTIMESTEPS", self.final_time)
        h = []
        u = []
        v = []
        if 0 in self.tps_obs:
            if len(self.point_obs) > 0:
                h.append(np.zeros((1, len(self.point_obs))))
                u.append(np.zeros((1, len(self.point_obs))))
                v.append(np.zeros((1, len(self.point_obs))))
                for k in self.point_obs:
                    h[self.tps_obs.index(0)][self.point_obs.index(k)] = \
                        self.t2d.get('MODEL.WATERDEPTH', k)
                    u[self.tps_obs.index(0)][self.point_obs.index(k)] = \
                        self.t2d.get('MODEL.VELOCITYU', k)
                    v[self.tps_obs.index(0)][self.point_obs.index(k)] = \
                        self.t2d.get('MODEL.VELOCITYV', k)
        # Beginning of the computation
        ntimesteps = self.t2d.get("MODEL.NTIMESTEPS")
        for i in range(ntimesteps):
            self.t2d.run_one_time_step()
            if i+1 in self.tps_obs:
                if len(self.point_obs) > 0:
                    h.append(np.zeros((1, len(self.point_obs))))
                    u.append(np.zeros((1, len(self.point_obs))))
                    v.append(np.zeros((1, len(self.point_obs))))
                    for k in self.point_obs:
                        h[self.tps_obs.index(i+1)][self.point_obs.index(k)] = \
                            self.t2d.get('MODEL.WATERDEPTH', k)
                        u[self.tps_obs.index(i+1)][self.point_obs.index(k)] = \
                            self.t2d.get('MODEL.VELOCITYU', k)
                        v[self.tps_obs.index(i+1)][self.point_obs.index(k)] = \
                            self.t2d.get('MODEL.VELOCITYV', k)
        return h, u, v

    def h_x(self, k):
        # k : Strickler coefficient
        h, _, _ = self.run_and_record_state_new(k)
        y = np.asmatrix(np.ravel(h)).T
        return y
