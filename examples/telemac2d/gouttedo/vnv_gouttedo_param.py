"""
Validation script for gouttedo
"""
from vvytel.parametric_study import AbstractParametricStudy

class MyParamStudy(AbstractParametricStudy):
    """
    Class for defining a parametric study example

    Args:
        AbstractParametricStudy (_type_): _description_
    """
    def _init(self):
        self.name = 'my_param'
        self.tag = []
        self.rank = 0

    def _pre(self):
        params = {
            'FRICTION COEFFICIENT':[i*5 for i in range(1,24)]
        }
        # base steering file path, module name as in other studies
        self.add_parametric_study('param_study', 'telemac2d', 't2d_gouttedo.cas', params)

    def _check_results(self):
        pass

    def _post(self):
        """ 
        Post-treatment processes
        """
        import os
        import matplotlib.pyplot as plt
        from postel.deco_vnv import decoVNV, decoVNV_1d, decoVNV_bar, decoVNV_markers
        from data_manip.extraction.telemac_file import TelemacFile
        # plot initialization
        plt.style.use('default')
        plt.rcParams.update(decoVNV)
        plt.rcParams.update(decoVNV_1d)
        #fig, ax = plt.subplots(1, 1, figsize=fig_size)
        res_files = []
        for key in self.studies.keys():
            print(key)
            study = self.studies[key]
            res_name = study.cas.get('RESULTS FILE')
            res_file_name = os.path.dirname(study.steering_file)+os.sep+res_name
            res_files.append(res_file_name)
            #file_name = study.steering_file
            #print("File name:", file_name)
            #res_file = study.cas.get('RESULTS FILE')
#            res_file = self.get_study_file(os.path.dirname(file_name)+':T2DRES')
        print("Result files:", res_files)
        fig, ax = plt.subplots(1, 1, figsize=(10,10))
        points = [(10.0, 10.0)]
        for idx, res_file in enumerate(res_files):
                res=TelemacFile(res_file)
                data = res.get_timeseries_on_points('WATER DEPTH', points)
                for i, _ in enumerate(points):
                    ax.plot(res.times, data[i, :], label=f'Run {idx+1} - Point {points[i]}')
                ax.set_xlabel('Time (s)')
                ax.set_ylabel('Water Depth (m)')
                ax.legend()
                del res
        fig.savefig('gouttedo_parametric_study.png', dpi=300)            
# Export expected symbol for validate_telemac importer
# validate_telemac imports the module and expects a `VnvStudy` attribute
# pointing to a class with signature (name, file_name, options).
# Provide a sensible default mapping to the example class.
VnvStudy = MyParamStudy
