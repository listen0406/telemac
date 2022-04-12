
"""
Validation script for sliding
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile

class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac2d']

    def _pre(self):
        """
        Defining the studies
        """

        # sliding T2D scalar mode
        cas = TelemacCas('t2d_sliding.cas', get_dico('telemac2d'))
        self.add_study('vnv_slide1_seq',
                       'telemac2d',
                       't2d_slide1.cas',
                       cas=cas)
        del cas

        # sliding T2D parallel mode
        cas = TelemacCas('t2d_sliding.cas', get_dico('telemac2d'))
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_slide1_par',
                       'telemac2d',
                       't2d_slide1_par.cas',
                       cas=cas)
        del cas


        # avalanching T2D scalar mode
        gai_cas = TelemacCas('gai_sliding.cas', get_dico('gaia'))
        gai_cas.set('FORMULA FOR SLOPE EFFECT', 4)
        gai_cas.set('SEDIMENT SLIDE', False)
        gai_cas.write('gai_slide2.cas')        

        cas = TelemacCas('t2d_sliding.cas', get_dico('telemac2d'))
        cas.set('GAIA STEERING FILE', 'gai_slide2.cas')                
        self.add_study('vnv_slide2_seq',
                       'telemac2d',
                       't2d_slide2.cas',
                       cas=cas)
        del cas

        # avalanching T2D parallel mode
        gai_cas = TelemacCas('gai_sliding.cas', get_dico('gaia'))
        gai_cas.set('FORMULA FOR SLOPE EFFECT', 4)
        gai_cas.set('SEDIMENT SLIDE', False)
        gai_cas.write('gai_slide2.cas')
        
        cas = TelemacCas('t2d_sliding.cas', get_dico('telemac2d'))
        cas.set('GAIA STEERING FILE', 'gai_slide2.cas')        
        cas.set('PARALLEL PROCESSORS', 4)
        self.add_study('vnv_slide2_par',
                       'telemac2d',
                       't2d_slide2_par.cas',
                       cas=cas)
        del cas
        
        
    def _check_results(self):
        """
        Post-treatment processes
        """


        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide1_seq:T2DRES',
                            'f2d_slide1.slf',
                            eps=[5e-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide1_par:T2DRES',
                            'f2d_slide1.slf',
                            eps=[3e-3])

        # Comparison between sequential and parallel run.
        self.check_epsilons('vnv_slide1_seq:T2DRES',
                            'vnv_slide1_par:T2DRES',
                            eps=[5e-3])

        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide2_seq:T2DRES',
                            'f2d_slide2.slf',
                            eps=[2e-3])

        # Comparison with the last time frame of the reference file.
#        self.check_epsilons('vnv_slide2_par:T2DRES',
#                            'f2d_slide2.slf',
#                            eps=[2e-3])

        # Comparison between sequential and parallel run.
       # self.check_epsilons('vnv_slide2_seq:T2DRES',
        #                    'vnv_slide2_par:T2DRES',
         #                   eps=[2e-3])

        
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide1_seq:GAIRES',
                            'gai_ref_slide1.slf',
                            eps=[2e-3])
        
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide1_par:GAIRES',
                            'gai_ref_slide1.slf',
                            eps=[2e-3])
        
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide2_seq:GAIRES',
                            'gai_ref_slide2.slf',
                            eps=[2e-3])
        
        # Comparison with the last time frame of the reference file.
        self.check_epsilons('vnv_slide2_par:GAIRES',
                            'gai_ref_slide2.slf',
                            eps=[2e-3])        

    def _post(self):
        """
        Post-treatment processes
        """
        import numpy as np
        from os import path
        from postel.plot_vnv import vnv_plot1d_polylines, vnv_plot2d, \
                vnv_plotbar, vnv_plotbar_cpu_times
        #======================================================================
        # GET TELEMAC RESULT FILES:
        #
        geom, _ = self.get_study_res('vnv_slide1_seq:T2DGEO', load_bnd=True)
        res, _ = self.get_study_res('vnv_slide1_seq:T2DRES')
        res2, _ = self.get_study_res('vnv_slide2_seq:T2DRES')
        resgai2, _ = self.get_study_res('vnv_slide2_seq:GAIRES')        

        # Load all results as a list:
        res_list, res_labels = self.get_study_res(module='T2D')

        # reference data for 20°
        refdata=np.array([[40,0],[70,-10.9191074371],[76.5,-10.9191074371],[106.5,0]])
        
        # Plot bathy longitudinal section:
        vnv_plot1d_polylines(\
            'BOTTOM',
            res,
            '',
            fig_size=(8, 2),
            record=0,
            fig_name='img/sliding_bathy',
            plot_bottom=True)

        # Plot mesh
        vnv_plot2d(\
            '',
            geom,
            fig_size=(10, 2),
            fig_name='img/sliding_mesh0',
            annotate_bnd=False,
            plot_mesh=True)

        # Plot mesh with boundaries
        vnv_plot2d(\
            '',
            geom,
            fig_size=(10, 2),
            fig_name='img/sliding_mesh',
            annotate_bnd=True,
            plot_mesh=True)

        #----------------------------------------------------------------------
        # Comparison of bottom (1D slice):
        vnv_plot1d_polylines(\
            'BOTTOM',
            res_list,
            res_labels,
            record=-1,
            fig_size=(8, 5),
            ref_data=refdata,
            ref_label='given angle of repose',                               
            fig_name='img/sliding_bottom',
            markers=True,
            markevery=15,
            y_label='Bottom (m)',
            plot_bottom=False)

        vnv_plot1d_polylines(\
            'BOTTOM',
            res,
            #record=[0,10,20,30,40,50,60,70,80,90,-1],
#            record=[0,-1],
            record=[0,1,2,3,4,5,6,7,8,9,-1],                             
            fig_size=(8, 5),
            #ref_data=refdata,
            #ref_label='given angle of repose',
            fig_name='img/sliding1_bottom_time',
            markers=True,
            markevery=15,
            y_label='Bottom (m)',
            plot_bottom=False)

        vnv_plot1d_polylines(\
            'BOTTOM',
            res2,
#            record=[0,10,20,30,40,50,60,70,80,90,-1], 
            record=[0,1,2,3,4,5,6,7,8,9,-1],
            #record = [0,-1],
            fig_size=(8, 5),
            #ref_data=refdata,
            #ref_label='given angle of repose',                             
            fig_name='img/sliding2_bottom_time',
            markers=True,
            markevery=15,
            y_label='Bottom (m)',
            plot_bottom=False)

        vnv_plot2d('BOTTOM',
                   res,
                   record=-1,
                   filled_contours=True,
                   fig_size=(10, 4),
                   cbar_label='Bottom evolution (m)',
                   aspect_ratio='equal',
                   vmax=0.0001,
                   vmin=-12,
                   fig_name='img/final_bottom1')
         
        vnv_plot2d('BOTTOM',
                   resgai2,
                   record=-1,
                   filled_contours=True,
                   fig_size=(10, 4),
                   cbar_label='Bottom evolution (m)',                   
                   aspect_ratio='equal',
                   vmax=0.0001,
                   vmin=-12,                   
                   fig_name='img/final_bottom2')           
        
