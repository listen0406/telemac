
"""
Validation script for hippodrome
"""
from vvytel.vnv_study import AbstractVnvStudy
from execution.telemac_cas import TelemacCas, get_dico
from data_manip.extraction.telemac_file import TelemacFile
import itertools
import numpy as np
import os
from postel.parser_output import get_latest_output_files
from postel.parser_output import OutputFileData
import pandas as pd
import matplotlib.pyplot as plt


class VnvStudy(AbstractVnvStudy):
    """
    Class for validation
    """

    def _init(self):
        """
        Defines the general parameter
        """
        self.rank = 2
        self.tags = ['telemac2d', 'gaia']

    def _pre(self):
        """
        Defining the studies
        """
        # #Full test
        gaia_schemes_list = ['gai_1NCOs_char.cas','gai_1NCOs_N.cas','gai_1NCOs_N_LIPS.cas','gai_1NCOs_PSI.cas','gai_1NCOs_PSI_LIPS.cas','gai_1NCOs_NERD.cas','gai_1NCOs_ERIA.cas']
        gaia_names_list = ['char','N','N_LIPS','PSI','PSI_LIPS','NERD','ERIA']
        telemac_schemes_H_list = [1,4,4,5,5,14,15]
        telemac_schemes_options_H_list = [1,1,4,1,4,1,1] # Does not matter for 14 and 15
        telemac_names_H_list = ['char','N','N_LIPS','PSI','PSI_LIPS','NERD','ERIA']
        telemac_schemes_U_list = [14]
        telemac_schemes_options_U_list = [1] # Does not matter for 14 and 15
        telemac_names_U_list = ['NERD']
        telemac_H_list = list(zip(telemac_schemes_H_list,telemac_schemes_options_H_list,telemac_names_H_list))
        telemac_U_list = list(zip(telemac_schemes_U_list,telemac_schemes_options_U_list,telemac_names_U_list))
        gaia_list = list(zip(gaia_schemes_list,gaia_names_list))
        iterables = [telemac_U_list, telemac_H_list, gaia_list]
        cartesian_product = [{'config_U': config_U, 'config_H': config_H, 'config_sed':config_sed} for config_U, config_H,config_sed in (itertools.product(*iterables))]
        configurations = np.array([np.array([telemac_scheme_U,telemac_option_U,name_U,telemac_scheme_H,telemac_option_H,name_H, telemac_scheme_sed,name_sed], dtype =object) for (telemac_scheme_U,telemac_option_U,name_U), (telemac_scheme_H,telemac_option_H,name_H),(telemac_scheme_sed,name_sed) in (itertools.product(*iterables))], dtype =object)
        configurations_df = pd.DataFrame(data=configurations, columns = ['TYPE OF ADVECTION (U)','SCHEME OPTION FOR ADVECTION OF VELOCITIES (U)','Name (U)','TYPE OF ADVECTION (H)','SCHEME OPTION FOR ADVECTION OF VELOCITIES (H)','Name (H)','GAIA STEERING FILE', 'Name (sed)'])
        condition_1 = configurations_df['Name (sed)']== 'ERIA'
        condition_2 = (configurations_df['Name (U)']== 'N')|(configurations_df['Name (H)']== 'N')|(configurations_df['Name (sed)']== 'N')
        
        condition_3 = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'char')|(configurations_df['Name (sed)']== 'char'))
        condition_3bis = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'N_LIPS')|(configurations_df['Name (sed)']== 'N_LIPS'))
        condition_3ter = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'PSI')|(configurations_df['Name (sed)']== 'PSI'))
        condition_3quart = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'PSI_LIPS')|(configurations_df['Name (sed)']== 'PSI_LIPS'))
        condition_3quint = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'NERD')|(configurations_df['Name (sed)']== 'NERD'))
        
        condition_4 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'char')
        condition_4bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_4ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'PSI')
        condition_4quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_4quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'NERD')
        condition_4sixte = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'N_LIPS')
        
        condition_5 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'char')
        condition_5bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_5ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'PSI')
        condition_5quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_5quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'NERD')

        condition_6 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'char')
        condition_6bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_6ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'PSI')
        condition_6quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_6quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'NERD')
        
        condition_7 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'char')
        condition_7bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_7ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'PSI')
        condition_7quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_7quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'NERD')

        condition_8 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'char')
        condition_8bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_8ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'PSI')
        condition_8quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_8quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'NERD')

        condition_9 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'char')
        condition_9bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_9ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'PSI')
        condition_9quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_9quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'NERD')


        exclude_df = configurations_df.loc[condition_1|condition_2|condition_3|condition_3bis|condition_3ter|condition_3quart|condition_3quint|
                    condition_4|condition_4bis|condition_4ter|condition_4quart|condition_4quint|condition_4sixte|
                    condition_5|condition_5bis|condition_5ter|condition_5quart|condition_5quint|
                    condition_6|condition_6bis|condition_6ter|condition_6quart|condition_6quint|
                    condition_7|condition_7bis|condition_7ter|condition_7quart|condition_7quint|
                    condition_8|condition_8bis|condition_8ter|condition_8quart|condition_8quint|
                    condition_9|condition_9bis|condition_9ter|condition_9quart|condition_9quint]
        print(exclude_df)

        indices_exclus = exclude_df.index
        configurations_df = configurations_df.drop(indices_exclus)
        for row in range(len(configurations_df)):
            cas = TelemacCas('t2d_1NCOs.cas', get_dico('telemac2d'))
            cas.set('TYPE OF ADVECTION',[configurations_df.iloc[row]['TYPE OF ADVECTION (U)'], configurations_df.iloc[row]['TYPE OF ADVECTION (H)']])
            cas.set('SCHEME OPTION FOR ADVECTION OF VELOCITIES',[configurations_df.iloc[row]['SCHEME OPTION FOR ADVECTION OF VELOCITIES (U)'], configurations_df.iloc[row]['SCHEME OPTION FOR ADVECTION OF VELOCITIES (H)']])
            cas.set('GAIA STEERING FILE',configurations_df.iloc[row]['GAIA STEERING FILE'])
            cas.set('TIME STEP',1.0)
            cas.set('LISTING PRINTOUT PERIOD',10)
            cas.set('GRAPHIC PRINTOUT PERIOD',10)
            cas_name = 't2d_1NCOs_U_{}_H_{}_sed_{}.cas'.format(configurations_df.iloc[row]['Name (U)'], configurations_df.iloc[row]['Name (H)'],configurations_df.iloc[row]['Name (sed)'])
            vnv_name = 'vnv_U_{}_H_{}_sed_{}'.format(configurations_df.iloc[row]['Name (U)'], configurations_df.iloc[row]['Name (H)'],configurations_df.iloc[row]['Name (sed)'])
            self.add_study(vnv_name,
                        'telemac2d',
                        cas_name,
                        cas=cas)

        # gaia_schemes_list = ['gai_1NCOs_char.cas','gai_1NCOs_N.cas']
        # gaia_names_list = ['char','N']
        # telemac_schemes_list = [1]
        # telemac_schemes_options_list = [1]
        # telemac_names_list = ['char']

        # for telemac_U_scheme, telemac_U_scheme_option,telemac_U_name in zip(telemac_schemes_list,telemac_schemes_options_list,telemac_names_list):
        #     for telemac_H_scheme, telemac_H_scheme_option,telemac_H_name in zip(telemac_schemes_list,telemac_schemes_options_list,telemac_names_list):
        #         for gaia_scheme, gaia_name in zip(gaia_schemes_list,gaia_names_list):
        #             cas = TelemacCas('t2d_1NCOs.cas', get_dico('telemac2d'))
        #             cas.set('TYPE OF ADVECTION',[telemac_U_scheme, telemac_H_scheme])
        #             cas.set('SCHEME OPTION FOR ADVECTION OF VELOCITIES',[telemac_U_scheme_option, telemac_H_scheme_option])
        #             cas.set('GAIA STEERING FILE',gaia_scheme)
        #             cas_name = 't2d_1NCOs_U_{}_H_{}_sed_{}.cas'.format(telemac_U_name,telemac_H_name,gaia_name)
        #             vnv_name = 'vnv_U_{}_H_{}_sed_{}'.format(telemac_U_name,telemac_H_name,gaia_name)
        #             self.add_study(vnv_name,
        #                         'telemac2d',
        #                         cas_name,
        #                         cas=cas)

        #             del cas
        

    def _check_results(self):
        """
        Post-treatment processes
        """

    def _post(self):
        """
        Post-treatment processes
        """
        gaia_schemes_list = ['gai_1NCOs_char.cas','gai_1NCOs_N.cas','gai_1NCOs_N_LIPS.cas','gai_1NCOs_PSI.cas','gai_1NCOs_PSI_LIPS.cas','gai_1NCOs_NERD.cas','gai_1NCOs_ERIA.cas']
        gaia_names_list = ['char','N','N_LIPS','PSI','PSI_LIPS','NERD','ERIA']
        telemac_schemes_H_list = [1,4,4,5,5,14,15]
        telemac_schemes_options_H_list = [1,1,4,1,4,1,1] # Does not matter for 14 and 15
        telemac_names_H_list = ['char','N','N_LIPS','PSI','PSI_LIPS','NERD','ERIA']
        telemac_schemes_U_list = [14]
        telemac_schemes_options_U_list = [1] # Does not matter for 14 and 15
        telemac_names_U_list = ['NERD']
        telemac_H_list = list(zip(telemac_schemes_H_list,telemac_schemes_options_H_list,telemac_names_H_list))
        telemac_U_list = list(zip(telemac_schemes_U_list,telemac_schemes_options_U_list,telemac_names_U_list))
        gaia_list = list(zip(gaia_schemes_list,gaia_names_list))
        iterables = [telemac_U_list, telemac_H_list, gaia_list]
        cartesian_product = [{'config_U': config_U, 'config_H': config_H, 'config_sed':config_sed} for config_U, config_H,config_sed in (itertools.product(*iterables))]
        configurations = np.array([np.array([telemac_scheme_U,telemac_option_U,name_U,telemac_scheme_H,telemac_option_H,name_H, telemac_scheme_sed,name_sed], dtype =object) for (telemac_scheme_U,telemac_option_U,name_U), (telemac_scheme_H,telemac_option_H,name_H),(telemac_scheme_sed,name_sed) in (itertools.product(*iterables))], dtype =object)
        configurations_df = pd.DataFrame(data=configurations, columns = ['TYPE OF ADVECTION (U)','SCHEME OPTION FOR ADVECTION OF VELOCITIES (U)','Name (U)','TYPE OF ADVECTION (H)','SCHEME OPTION FOR ADVECTION OF VELOCITIES (H)','Name (H)','GAIA STEERING FILE', 'Name (sed)'])
        condition_1 = configurations_df['Name (sed)']== 'ERIA'
        condition_2 = (configurations_df['Name (U)']== 'N')|(configurations_df['Name (H)']== 'N')|(configurations_df['Name (sed)']== 'N')
        
        condition_3 = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'char')|(configurations_df['Name (sed)']== 'char'))
        condition_3bis = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'N_LIPS')|(configurations_df['Name (sed)']== 'N_LIPS'))
        condition_3ter = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'PSI')|(configurations_df['Name (sed)']== 'PSI'))
        condition_3quart = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'PSI_LIPS')|(configurations_df['Name (sed)']== 'PSI_LIPS'))
        condition_3quint = (configurations_df['Name (U)']== 'PSI')&((configurations_df['Name (H)']== 'NERD')|(configurations_df['Name (sed)']== 'NERD'))
        
        condition_4 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'char')
        condition_4bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_4ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'PSI')
        condition_4quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_4quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'NERD')
        condition_4sixte = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'char')&(configurations_df['Name (sed)']== 'N_LIPS')
        
        condition_5 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'char')
        condition_5bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_5ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'PSI')
        condition_5quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_5quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'N_LIPS')&(configurations_df['Name (sed)']== 'NERD')

        condition_6 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'char')
        condition_6bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_6ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'PSI')
        condition_6quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_6quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI')&(configurations_df['Name (sed)']== 'NERD')
        
        condition_7 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'char')
        condition_7bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_7ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'PSI')
        condition_7quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_7quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'PSI_LIPS')&(configurations_df['Name (sed)']== 'NERD')

        condition_8 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'char')
        condition_8bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_8ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'PSI')
        condition_8quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_8quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'NERD')&(configurations_df['Name (sed)']== 'NERD')

        condition_9 = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'char')
        condition_9bis = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'N_LIPS')
        condition_9ter = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'PSI')
        condition_9quart = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'PSI_LIPS')
        condition_9quint = (configurations_df['Name (U)']== 'ERIA')&(configurations_df['Name (H)']== 'ERIA')&(configurations_df['Name (sed)']== 'NERD')


        exclude_df = configurations_df.loc[condition_1|condition_2|condition_3|condition_3bis|condition_3ter|condition_3quart|condition_3quint|
                    condition_4|condition_4bis|condition_4ter|condition_4quart|condition_4quint|condition_4sixte|
                    condition_5|condition_5bis|condition_5ter|condition_5quart|condition_5quint|
                    condition_6|condition_6bis|condition_6ter|condition_6quart|condition_6quint|
                    condition_7|condition_7bis|condition_7ter|condition_7quart|condition_7quint|
                    condition_8|condition_8bis|condition_8ter|condition_8quart|condition_8quint|
                    condition_9|condition_9bis|condition_9ter|condition_9quart|condition_9quint]

        indices_exclus = exclude_df.index
        configurations_df = configurations_df.drop(indices_exclus)
        cas_names_list=[]
        vnv_names_list=[]
        for row in range(len(configurations_df)):
            cas_name = 't2d_1NCOs_U_{}_H_{}_sed_{}.cas'.format(configurations_df.iloc[row]['Name (U)'], configurations_df.iloc[row]['Name (H)'],configurations_df.iloc[row]['Name (sed)'])
            cas_names_list.append(cas_name)
            vnv_name = 'vnv_U_{}_H_{}_sed_{}'.format(configurations_df.iloc[row]['Name (U)'], configurations_df.iloc[row]['Name (H)'],configurations_df.iloc[row]['Name (sed)'])
            vnv_names_list.append(vnv_name)
        
        
        sediment_profile_multi_df = pd.DataFrame()
        for cas_name, vnv_name in zip(cas_names_list,vnv_names_list):
            adresse = os.path.join(os.path.join(os.path.join(os.path.join(os.getcwd(),"vnv_hippodrome_masse2"),vnv_name),"S11.gfortran.dyn"),cas_name)
            file_name = get_latest_output_files(adresse)
            if file_name:
                file_name = file_name[0]
                print(file_name)
            OutFile = OutputFileData(file_name)
            sediment_profile = OutFile.get_sediment_mass_profile()
            sediment_profile_array = (sediment_profile[1])["total"]
            sediment_profile_df = pd.DataFrame(data = sediment_profile_array, columns = [cas_name])
            sediment_profile_multi_df =pd.concat((sediment_profile_multi_df,sediment_profile_df),axis=1)

        print(sediment_profile_multi_df)
        row_index = 3
        max_column = sediment_profile_multi_df.iloc[row_index].idxmax()
        print(max_column)
        print(sediment_profile_multi_df[max_column])

        condition = sediment_profile_multi_df.iloc[row_index]/sediment_profile_multi_df.iloc[0] > 0.9999999999999999
        columns_satisfying_condition = sediment_profile_multi_df.columns[condition].tolist()
        print(f"Les colonnes satisfaisant la condition au rang {row_index} sont : {columns_satisfying_condition}")


        fig, ax = plt.subplots(1, 1, figsize=(24, 12))        
        # sediment_profile_multi_df[['t2d_1NCOs_U_NERD_H_char_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_char_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_PSI_LIPS.cas']].plot(ax=ax)
        sediment_profile_multi_df[['t2d_1NCOs_U_NERD_H_char_sed_char.cas', 't2d_1NCOs_U_NERD_H_char_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_char_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_char_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_char_sed_NERD.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_char.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_N_LIPS_sed_NERD.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_char.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_sed_NERD.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_char.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_PSI_LIPS_sed_NERD.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_char.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_NERD_sed_NERD.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_char.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_N_LIPS.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_PSI.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_PSI_LIPS.cas', 't2d_1NCOs_U_NERD_H_ERIA_sed_NERD.cas']].plot(ax=ax)
        ax.legend(bbox_to_anchor=(1.05, 1), loc='upper left')
        plt.subplots_adjust(left=0, right=0.8, top=0.9, bottom=0.1)
        fig.savefig('essai2.png')
        plt.close()
        # help(OutFile)

