
"""
Validation script for vegetation_shields
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
from math import atan, degrees

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 4
# ranks 4: to test particular feature/function
        self.tags = ['telemac2d', 'gaia']
# 9h for debug but not sufficient for R9 and NP1:
# +12h for intel.debug
        self.walltime = '15:00:00'

    def _pre(self):
        """
        Defining the studies
        """

        # T2D+GAI scalar mode
        self.add_study('vnv_scal',
                       'telemac2d',
                       't2d_veg.cas')

        # T2D+GAI parallel mode
        cas = TelemacCas('t2d_veg.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_paral',
                       'telemac2d',
                       't2d_veg_par.cas',
                       cas=cas)

        # T2D+GAI scalar with different input parameter (scenario 2R9)
        cas = TelemacCas('t2d_veg.cas', get_dico('telemac2d'))
        cas.set('PRESCRIBED FLOWRATES',[0., 0.009])
        cas.set('PRESCRIBED ELEVATIONS',[10.038695, 0.0])
        cas.set('PREVIOUS COMPUTATION FILE','r2d_veg_init-R9.slf')

        sed_cas = TelemacCas('gai_veg-t2d.cas', get_dico('gaia'))
        sed_cas.set('PRESCRIBED SOLID DISCHARGES',[0.,1.21259E-04])
        sed_cas.write('gai_veg-R9.cas')
        cas.set('GAIA STEERING FILE','gai_veg-R9.cas')
        cas.set('DURATION',[50400.])

        self.add_study('vnv_R9_scal',
                       'telemac2d',
                       't2d_veg-R9.cas',
                       cas=cas)

        # T2D+GAI parallel with different input parameter (scenario 2R9)
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_R9_par',
                       'telemac2d',
                       't2d_veg-R9_par.cas',
                       cas=cas)
#
        del cas

        # T2D+GAI scalar with different input parameter (scenario 3R10)
        cas = TelemacCas('t2d_veg.cas', get_dico('telemac2d'))
        cas.set('PRESCRIBED FLOWRATES',[0., 0.010])
        cas.set('PRESCRIBED ELEVATIONS',[10.028009, 0.0])
        cas.set('PREVIOUS COMPUTATION FILE','r2d_veg_init-R10.slf')

        sed_cas = TelemacCas('gai_veg-t2d.cas', get_dico('gaia'))
        sed_cas.set('PRESCRIBED SOLID DISCHARGES',[0.,0.000507836])
        sed_cas.write('gai_veg-R10.cas')
        cas.set('GAIA STEERING FILE','gai_veg-R10.cas')

        self.add_study('vnv_R10_scal',
                       'telemac2d',
                       't2d_veg-R10.cas',
                       cas=cas)

        # T2D+GAI parallel with different input parameter (scenario 3R10)
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_R10_par',
                       'telemac2d',
                       't2d_veg-R10_par.cas',
                       cas=cas)
#
        del cas
#
        # T2D+GAI scalar with different input parameter (scenario NP1)
        cas = TelemacCas('t2d_veg.cas', get_dico('telemac2d'))
        cas.set('PRESCRIBED FLOWRATES',[0., 0.010])
        cas.set('PRESCRIBED ELEVATIONS',[10.0345055, 0.0])
        cas.set('PREVIOUS COMPUTATION FILE','r2d_veg_init-NP1.slf')

        sed_cas = TelemacCas('gai_veg-t2d.cas', get_dico('gaia'))
        sed_cas.set('PRESCRIBED SOLID DISCHARGES',[0.,9.4571E-05])
        sed_cas.write('gai_veg-NP1.cas')
        cas.set('GAIA STEERING FILE','gai_veg-NP1.cas')
        cas.set('DURATION',[50400.])

        self.add_study('vnv_NP1_scal',
                       'telemac2d',
                       't2d_veg-NP1.cas',
                       cas=cas)

        # T2D+GAI parallel with different input parameter (scenario NP1)
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_NP1_par',
                       'telemac2d',
                       't2d_veg-NP1_par.cas',
                       cas=cas)
#
        del cas
#
        # T2D+GAI scalar with different input parameter (scenario NP2)
        cas = TelemacCas('t2d_veg.cas', get_dico('telemac2d'))
        cas.set('PRESCRIBED FLOWRATES',[0., 0.020])
        cas.set('PRESCRIBED ELEVATIONS',[10.004703, 0.0])
        cas.set('PREVIOUS COMPUTATION FILE','r2d_veg_init-NP2.slf')

        sed_cas = TelemacCas('gai_veg-t2d.cas', get_dico('gaia'))
        sed_cas.set('PRESCRIBED SOLID DISCHARGES',[0.,0.0033683])
        sed_cas.write('gai_veg-NP2.cas')
        cas.set('GAIA STEERING FILE','gai_veg-NP2.cas')

        self.add_study('vnv_NP2_scal',
                       'telemac2d',
                       't2d_veg-NP2.cas',
                       cas=cas)

        # T2D+GAI parallel with different input parameter (scenario NP2)
        cas.set('PARALLEL PROCESSORS', 4)

        self.add_study('vnv_NP2_par',
                       'telemac2d',
                       't2d_veg-NP2_par.cas',
                       cas=cas)
#
        del cas
#
    def _check_results(self):
        """
        Post-treatment processes
        """

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_scal:GAIRES',
                            'gai_ref_veg-t2d.slf',
                            eps=[0.1])

        # Comparison parallel run with the last time frame of the reference file.
        self.check_epsilons('vnv_paral:GAIRES',
                            'gai_ref_veg-t2d.slf',
                            eps=[0.1])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_scal:GAIRES',
                            'vnv_paral:GAIRES',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_scal:T2DRES',
                            'f2d_veg-t2d.slf',
                            eps=[0.1])

        # Comparison parallel run with the last time frame of the reference file.
        self.check_epsilons('vnv_paral:T2DRES',
                            'f2d_veg-t2d.slf',
                            eps=[0.1])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_scal:T2DRES',
                            'vnv_paral:T2DRES',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_R9_scal:GAIRES',
                            'gai_ref_veg_R9-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_R9_scal:T2DRES',
                            'f2d_veg_R9-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_R10_scal:GAIRES',
                            'gai_ref_veg_R10-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_R10_scal:T2DRES',
                            'f2d_veg_R10-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_NP1_scal:GAIRES',
                            'gai_ref_veg_NP1-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_NP1_scal:T2DRES',
                            'f2d_veg_NP1-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_NP2_scal:GAIRES',
                            'gai_ref_veg_NP2-t2d.slf',
                            eps=[0.1])

        # Comparison sequential run with the last time frame of the reference file.
        self.check_epsilons('vnv_NP2_scal:T2DRES',
                            'f2d_veg_NP2-t2d.slf',
                            eps=[0.1])

    def _post(self):
        """
        Post-treatment processes
        """
        from postel.plot_vnv import vnv_plot2d, vnv_plot1d_polylines,vnv_plot1d_history
        from postel.plot1d import plot1d
        import numpy as np
        import matplotlib.pyplot as plt
        from os import path
        from scipy import optimize
        from data_manip.computation.polyline_integrals import flux_2d

        # Getting the name of the geometry and result file of the sequential run

        geom_res, _ = self.get_study_res('vnv_scal:T2DGEO', load_bnd=True)
        res_file = self.get_study_file('vnv_scal:GAIRES')
        bnd_file = self.get_study_file('vnv_scal:T2DCLI')
        res_seq = TelemacFile(res_file, bnd_file=bnd_file)
        res_vnv_1_gaires, _ = self.get_study_res('vnv_scal:GAIRES')
        res_vnv_2_gaires, _ = self.get_study_res('vnv_R9_scal:GAIRES')
        res_vnv_3_gaires, _ = self.get_study_res('vnv_R10_scal:GAIRES')
        res_vnv_4_gaires, _ = self.get_study_res('vnv_NP1_scal:GAIRES')
        res_vnv_5_gaires, _ = self.get_study_res('vnv_NP2_scal:GAIRES')
        res_vnv_1_telres, _ = self.get_study_res('vnv_scal:T2DRES')
        res_vnv_2_telres, _ = self.get_study_res('vnv_R9_scal:T2DRES')
        res_vnv_3_telres, _ = self.get_study_res('vnv_R10_scal:T2DRES')
        res_vnv_4_telres, _ = self.get_study_res('vnv_NP1_scal:T2DRES')
        res_vnv_5_telres, _ = self.get_study_res('vnv_NP2_scal:T2DRES')
#
        res_t2d = [res_vnv_1_telres,res_vnv_2_telres,res_vnv_3_telres,res_vnv_4_telres,res_vnv_5_telres]
        res_gai = [res_vnv_1_gaires,res_vnv_2_gaires,res_vnv_3_gaires,res_vnv_4_gaires,res_vnv_5_gaires]
#
        exp=['R20','R9','R10','NP1','NP2']
        #======================================================================
        # DESCRIPTION PLOTS:
        #
        # Plot 2d mesh and boundaries:
#
        vnv_plot2d(\
            'BOTTOM',
            geom_res,
            record=0,
            fig_size=(12, 2),
            fig_name="img/veg-t2d_mesh",
            annotate_bnd=True,
            plot_mesh=True)
#
        # Plot SOLID DISCHARGE on several sections of the channel
#
        line1 = [np.array([2., 0.]),np.array([2., 0.5])]
        line2 = [np.array([5., 0.]),np.array([5., 0.5])]
        line3 = [np.array([10., 0.]),np.array([10., 0.5])]
        line4 = [np.array([13., 0.]),np.array([13., 0.5])]
        line_num = [10]
#
        discharge1=[0]*5
        discharge2=[0]*5
        discharge3=[0]*5
        discharge4=[0]*5
#
        # Imposed discharge for different scenarios
        dis=[0.00375695,1.21259E-04,0.000507836,9.4571E-05,0.0033683]
#
        # Getting array of time values from file
        times = [res_vnv_1_gaires.times,res_vnv_2_gaires.times,res_vnv_3_gaires.times,res_vnv_4_gaires.times,res_vnv_5_gaires.times]
#
        for j in range(5):
#
          line_discrete1, line_abs_curv, qsb_x1 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH X',line1,line_num)
          line_discrete1, line_abs_curv, qsb_y1 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH Y',line1,line_num)
          discharge1[j] = flux_2d(line_discrete1, qsb_x1, qsb_y1)
          line_discrete2, line_abs_curv, qsb_x2 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH X',line2,line_num)
          line_discrete2, line_abs_curv, qsb_y2 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH Y',line2,line_num)
          discharge2[j] = flux_2d(line_discrete2, qsb_x2, qsb_y2)
          line_discrete3, line_abs_curv, qsb_x3 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH X',line3,line_num)
          line_discrete3, line_abs_curv, qsb_y3 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH Y',line3,line_num)
          discharge3[j] = flux_2d(line_discrete2, qsb_x3, qsb_y3)
          line_discrete4, line_abs_curv, qsb_x4 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH X',line4,line_num)
          line_discrete4, line_abs_curv, qsb_y4 = res_gai[j].get_timeseries_on_polyline('SOLID DISCH Y',line4,line_num)
          discharge4[j] = flux_2d(line_discrete4, qsb_x4, qsb_y4)
#
           # Relative errors between computed discharges along sections and imposed discharges
#          print("errors on discharges",(discharge1[j][-1]-dis[j])/dis[j],(discharge2[j][-1]-dis[j])/dis[j],(discharge3[j][-1]-dis[j])/dis[j],(discharge4[j][-1]-dis[j])/dis[j],exp[j])

          #Initialising figure
          fig, ax = plt.subplots(figsize=(10,10))
#
          plot1d(ax, times[j]/3600., discharge1[j], 'x=2')
          plot1d(ax, times[j]/3600., discharge2[j], 'x=5')
          plot1d(ax, times[j]/3600., discharge3[j], 'x=10')
          plot1d(ax, times[j]/3600., discharge4[j], 'x=13')
          ax.hlines(y=dis[j], xmin=0, xmax=times[j][-1]/3600, ls='--',label='imposed discharge')
          ax.set_ylabel('Q$_s$ (kg/s)')
          ax.set_xlabel('t (h)')
          ax.set_ylim(top=discharge4[j][-1]+0.0001)
          plt.title(exp[j])
          # Displaying legend
          ax.legend()
          print(" "*8+"~> Plotting img/SolidDischarge"+exp[j])
          # Saving figure
          plt.savefig('img/SolidDischarge'+exp[j]+'.png')
          plt.close('all')
#
          # Plot FREE SURFACE and BOTTOM at final time
#
          fig, ax = plt.subplots(figsize=(10,3))

          poly_points = [[0.,0.25],[15.,0.25]]

          poly_number =[400]

          poly_coord, abs_curv,bottom=res_t2d[j].get_timeseries_on_polyline('BOTTOM', poly_points, poly_number)
          poly_coord, abs_curv,free_surf=res_t2d[j].get_timeseries_on_polyline('FREE SURFACE', poly_points, poly_number)

          plot1d(ax, abs_curv ,bottom[:,-1],
                 x_label='x (m)',
                 plot_label='Final bed elevation')

          plot1d(ax, abs_curv ,free_surf[:,-1],
                 x_label='x (m)',
                 y_label='y (m)',
                 plot_label='Final free surface elevation')

          # Vertical lines to distiguish differente vegetation zones
          plt.axvline(x = 0.825 , color = 'g', ls='--' )
          plt.axvline(x = 4.825, color = 'g', ls='--' )
          plt.axvline(x = 8.375, color = 'g', ls='--' )
          plt.axvline(x = 11.875, color = 'g', ls='--' )
          plt.title(exp[j])
#          plt.ylim(9.88,10.10)
          ax.legend()
          print(" "*8+"~> Plotting img/final_state"+exp[j])
          plt.savefig('img/final_state'+exp[j]+'.png')
          plt.close('all')
#
        # One figure section by section with all configurations for time evolution of solid discharge
#
        #Initialising figure
        fig, ax = plt.subplots(figsize=(10,10))
#
        for j in range(5):
          plot1d(ax, times[j], discharge1[j], 'x=2_'+exp[j])
#
        ax.set_ylim(top=0.004)
        ax.set_ylabel('Q$_s$ (kg/s)')
        ax.set_xlabel('t (h)')
        # Displaying legend
        ax.legend()
        print(" "*8+"~> Plotting img/SolidDischargeX=2")
        # Saving figure
        plt.savefig('img/SolidDischargeX=2.png')
        plt.close('all')
#
        #Initialising figure
        fig, ax = plt.subplots(figsize=(10,10))
#
        for j in range(5):
          plot1d(ax, times[j], discharge2[j], 'x=5_'+exp[j])
#
        ax.set_ylim(top=0.004)
        ax.set_ylabel('Q$_s$ (kg/s)')
        ax.set_xlabel('t (h)')
        # Displaying legend
        ax.legend()
        print(" "*8+"~> Plotting img/SolidDischargeX=5")
        # Saving figure
        plt.savefig('img/SolidDischargeX=5.png')
        plt.close('all')
#
        #Initialising figure
        fig, ax = plt.subplots(figsize=(10,10))
#
        for j in range(5):
          plot1d(ax, times[j], discharge3[j], 'x=10_'+exp[j])
#
        ax.set_ylim(top=0.004)
        ax.set_ylabel('Q$_s$ (kg/s)')
        ax.set_xlabel('t (h)')
        # Displaying legend
        ax.legend()
        print(" "*8+"~> Plotting img/SolidDischargeX=10")
        # Saving figure
        plt.savefig('img/SolidDischargeX=10.png')
        plt.close('all')
#
        #Initialising figure
        fig, ax = plt.subplots(figsize=(10,10))
#
        for j in range(5):
          plot1d(ax, times[j]/3600., discharge4[j], 'x=13_'+exp[j])
#
        ax.set_ylim(top=0.004)
        ax.set_ylabel('Q$_s$ (kg/s)')
        ax.set_xlabel('t (h)')
        # Displaying legend
        ax.legend()
        print(" "*8+"~> Plotting img/SolidDischargeX=13")
        # Saving figure
        plt.savefig('img/SolidDischargeX=13.png')
        plt.close('all')
#
        # Computing mean value along 4 regions in the channel (middle section) to compare results with data
#
        mean=[]
        # List of points defining the polyline (we skip transition zones between different regions)
        poly_points_l1 = [[2.5,0.25], [4.,0.25]]
        poly_points_l2 = [[6.,0.25], [8.,0.25]]
        poly_points_l3 = [[9.,0.25], [10.5,0.25]]
        poly_points_l4 = [[12.85,0.25], [14.0,0.25]]
#
        # List of number of discretized points for each polyline segment
        poly_number =[100]
#
        for j in range(5):
          # Getting water depth values over time for each discretized points of the polyline
          poly_coord, abs_curv,values_polylines_l1=res_t2d[j].get_timeseries_on_polyline('WATER DEPTH', poly_points_l1, poly_number)
          poly_coord, abs_curv,values_polylines_l2=res_t2d[j].get_timeseries_on_polyline('WATER DEPTH', poly_points_l2, poly_number)
          poly_coord, abs_curv,values_polylines_l3=res_t2d[j].get_timeseries_on_polyline('WATER DEPTH', poly_points_l3, poly_number)
          poly_coord, abs_curv,values_polylines_l4=res_t2d[j].get_timeseries_on_polyline('WATER DEPTH', poly_points_l4, poly_number)
#
          # Compute mean values at last time step in ascii file
#
          mean_l1=np.mean(values_polylines_l1[:,-1])
          mean_l2=np.mean(values_polylines_l2[:,-1])
          mean_l3=np.mean(values_polylines_l3[:,-1])
          mean_l4=np.mean(values_polylines_l4[:,-1])
#
          mean=np.append(mean,[mean_l1,mean_l2,mean_l3,mean_l4])
#
        # x contains data from experiment
        x=np.array([0.155,0.136,0.127,0.102,0.115,0.097,0.093,0.080,0.111,0.099,0.098,0.076,0.112,0.096,0.088,0.078,0.132,0.110,0.100,0.092])
        error=x-mean
#        print(" "*8+"error:data-res",error)
#
        # Scatter plot
        plt.scatter(x, mean,marker="D")
        # Obtain m (slope) and b(intercept) of linear regression line
        m, b = np.polyfit(x, mean, 1)
        # Add linear regression line to scatterplot
        plt.plot(x, m*x+b,ls='--')
        plt.plot(x, x,'k', ls='--',label='y=x')
        plt.xlim(0.05,0.17)
        plt.ylim(0.05,0.17)
        plt.xlabel('Experiment')
        plt.ylabel('Numerical simulation')
        plt.legend()
        plt.text(0.12,0.07,"y={:1.3f}".format(m)+"x {:1.3f}".format(b) )
        plt.title('Water depth [m]')
        print(" "*8+"Regression: linear function y = mx + b")
        print(" "*8+"Value of m",m)
        print(" "*8+"Value of b",b)
#
        def test_func(x, a, b):
           return a*x+b
#
        params, params_covariance = optimize.curve_fit(test_func, x, mean)
        perr = np.sqrt(np.diag(params_covariance))
#        print('params of fitting curve:',params)
#        print('params covariance:',params_covariance)
#        print('standard dev on params of fitting curve:',perr)
#
        # Compute predicted values by linear model
        predicted=params[0]*x+params[1]
        mse= np.sum((mean-predicted)**2)/len(x)
        rmse = np.sqrt(mse)
        print(" "*8+"RMSE:",rmse)
        rss=np.sum((mean-predicted)**2)
        aver_y=np.sum(mean)/len(mean)
        tss=np.sum((mean-aver_y)**2)
        R2=1-rss/tss
        print(" "*8+"R2:",R2)
        plt.text(0.12,0.06,"R$^2$={:1.3f}".format(R2))
        # Saving figure
        plt.savefig('img/experiment_simulation.png')
        plt.close('all')
