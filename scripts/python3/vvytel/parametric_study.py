"""
Parametric study helpers for launching parameter sweeps.

This module provides an AbstractParametricStudy class that extends
AbstractVnvStudy and adds a convenience method to create multiple
`Study` instances by varying keywords in a steering file.
"""
from itertools import product
from os import path, makedirs

from execution.study import Study
from execution.telemac_cas import TelemacCas, get_dico
from utils.exceptions import TelemacException
from vvytel.vnv_study import AbstractVnvStudy


class AbstractParametricStudy(AbstractVnvStudy):
    """
    Extension of AbstractVnvStudy to allow creating parametric studies.

    Use `add_parametric_study` to declare a set of runs built by taking
    the Cartesian product of provided parameter lists. Each run obtains
    a unique study name derived from the base name and the parameter
    values.
    """

    def add_parametric_study(self, base_name, module, steering_file, params,
                             name_fmt=None):
        """
        Add multiple studies derived from a base steering file by varying
        keywords.

        @param base_name (str): base name for the parametric study group
        @param module (str): telemac-mascaret module name (e.g. 'telemac2d')
        @param steering_file (str): path to the base steering file
        @param params (dict): mapping of keyword -> list of values to try
        @param name_fmt (callable or None): optional callable(keys, vals)
               -> str to produce the study name. If None a default name is
               constructed by joining `keyvalue` tokens.
        """

        if not isinstance(params, dict) or any(len(v) == 0 for v in params.values()):
            raise TelemacException("`params` must be a dict of non-empty lists")

        keys = list(params.keys())
        value_lists = [params[k] for k in keys]
        for combo in product(*value_lists):
            print('Creating run for parameter set:', dict(zip(keys, combo)),combo)
            # Build run name
            if name_fmt is not None:
                run_name = name_fmt(keys, combo)
            else:
                tokens = [f"{str(k).replace(' ','_')}_{str(v).replace(' ', '')}" for k, v in zip(keys, combo)]
                run_name = base_name + '_' + '_'.join(tokens)
            print('Generated run name:', run_name)
            run_name = run_name.replace('/', '_')

            if run_name in self.studies:
                raise TelemacException(f"Run name {run_name} already exists")

            # Prepare vnv working dir and steering paths
            vnv_wkg = self.build_vnv_working_dir(run_name)
            if not path.exists(vnv_wkg):
                makedirs(vnv_wkg, exist_ok=True)

            vnv_steering = path.join(vnv_wkg, path.basename(steering_file))

            # Create modified steering
            dico = get_dico(module)
            cas = TelemacCas(steering_file, dico, check_files=False)
            print('keys and combo:', keys, combo)
            print(dict(zip(keys, combo)))
            for key, value in zip(keys, combo):
                print('Setting parameter:', key, 'to', value)
                cas.set(key, value)

            cas.write(vnv_steering)

            # Copy inputs from original case into vnv working dir
            tmp_study = Study(steering_file, module, '')
            tmp_study.copy_files(vnv_wkg, verbose=self.options.verbose,
                                 copy_cas_file=False)
            del tmp_study

            working_dir = '' if module == 'mascaret' else path.join(vnv_wkg, 'tmp_' + run_name)

            self.studies[run_name] = Study(vnv_steering, module, working_dir)
