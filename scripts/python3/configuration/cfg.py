"""
Provide a class to manage a build configuration.
"""
import configparser
import re
from os import environ, path, walk
from socket import gethostname

from configuration.config_tools import (get_files_validation_telemac,
                                        get_telemac_modules,
                                        parse_user_modules)
from utils.exceptions import TelemacException


class Config():
    """
    Class used to manage all information related to a build configuration
    """
    def __init__(self):
        self.config = {}
        self.cfg_file = ''

    def read_cfg(self):
        """
        Read the content of the config file and store it in self.config.
        """
        # Read the configuration file
        cfgfile = configparser.RawConfigParser()
        try:
            cfgfile.read(self.cfg_file, encoding='utf-8')
        except configparser.Error as xcpt:
            raise TelemacException(
                 f'Error while reading {self.cfg_file}: {str(xcpt)}')

        # All information should be located under the general section
        if 'general' in cfgfile:
            self.config = dict(cfgfile.items('general'))

    def parse_cfg_file(self, cfg_file, root_dir, build_dir):
        """
        Parse the content of a given TELEMAC configuration file.

        @param cfg_file (string) Path TELEMAC configuration file.
        @param root_dir (string) Path to TELEMAC root directory.
        @param build_dir (string) Path to TELEMAC build directory.
        """
        if cfg_file != '':
            # Check that the file exists
            if not path.exists(cfg_file):
                raise TelemacException(f'Could not find {cfg_file}')

            self.cfg_file = cfg_file

            # Parse it
            self.read_cfg()

            # Replace user keys throughout
            key_sqbrack = re.compile(r'(?P<brack>\[[\w_.-~=+]*?\])')  # ,re.I)

            key_records = []
            for cfgkey in self.config:
                for k in re.findall(key_sqbrack, self.config[cfgkey]):
                    key_records.append(k)
            # ~~> replacing [key] by its value, if so defined
            for k in key_records:
                key = k.strip("[]")
                for cfgkey in self.config:
                    if key in self.config:
                        self.config[cfgkey] = self.config[cfgkey].replace(
                            k, self.config[key]
                        )
            # ~~> defaulting [key] to the environment, if so defined
            for cfgkey in self.config:
                for k in re.findall(key_sqbrack, self.config[cfgkey]):
                    key = k.strip("[]")
                    if key in environ:
                        self.config[cfgkey] = self.config[cfgkey].replace(
                            k, environ[key]
                        )
                    else:
                        print(
                            f"... Could not find special key {k} in key {cfgkey}"
                        )

        # Set root key if not defined
        if root_dir != '':
            self.config['root'] = path.normpath(root_dir)

        # Set build key if not defined
        if build_dir != '':
            self.config['build'] = path.normpath(build_dir)

        # Set val_root key if not defined
        if 'val_root' not in self.config:
            val_root = path.realpath(path.join(self.config['root'], 'examples'))
        else:
            val_root = self.config['val_root'].replace(
                '<root>', path.realpath(self.config['root'])
            )
            if not path.isdir(val_root):
                raise TelemacException(
                    '\nNot able to find your validation set from the path: '
                    f'{val_root}\n\n ... check the val_root key in your '
                    'configuration file'
                )
        self.config['val_root'] = val_root

    def get_config_key(self, key, there=False, empty=False):
        """
        Get the value of a key. Further, test if the key is there and if it is
        is empty -- Return the value

        @param key (string) key of cfg dict.
        @param there (boolean) test if the key is there
        @param empty (boolean) test if it is empty

        @return value of a key from the config cfg
        """
        # ~~ Get the root of the System ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        if there and key not in self.config:
            raise TelemacException(\
                    '\nKey {} required in configuration '
                    '(or on the command line as an option) \n'.format(key))
        if empty and self.config[key] == '':
            raise TelemacException(\
                    '\nKey {} required non empty field '
                    '(or on the command line as an option) \n'.format(key))
        return self.config.get(key, '')

    def get_root(self):
        """
        Returns the root directory of the TELEMAC installation
        """
        return self.config.get('root', '')

    def get_build(self):
        """
        Returns the build directory of the TELEMAC installation
        """
        return self.config.get('build', '')

    def get_val_root(self):
        """
        Returns the validation directory of the TELEMAC installation
        """
        return self.config.get('val_root', '')

    def get_version(self):
        """
        Returns the version version of the Telemac configuration if none in
        systel.cfg file will return main
        """
        return self.config.get('version', 'main')

    def has_mpi(self):
        """
        Returns true if the MPI execution command is set, otherwise false.
        """
        return self.config.get('mpi_cmdexec', '') != ''

    def light_dump(self):
        """
        Light dump for a configuration
        """
        print('\n\n' + '~' * 72 + '\n')
        if 'brief' in self.config:
            print('\n    +> '
                  + '\n    |  '.join(self.config['brief'].split('\n'))
                  + '\n')
        print('    +> root:    ' + self.config['root'])
        print('    +> build:   ' + self.config['build'])

        modules = sorted(self.config['MODULES'].keys())
        n_mod = len(modules)
        n_mod_per_line = 4
        str_mod = ' / '.join(modules[0:n_mod_per_line]) + "\n"
        intent = '                '
        for i in range(1, n_mod//n_mod_per_line):
            tmp_mod = modules[i*n_mod_per_line:(i+1)*n_mod_per_line]
            str_mod += intent+'  / '.join(tmp_mod) + "\n"
            last = i
        str_mod += intent+' / '.join(modules[(last+1)*n_mod_per_line:])

        print('    +> modules: ' + str_mod)

    def compute_zip_info(self):
        """
        Extract information for zipping files
        """
        self.config['ZIPPER'] = self.get_config_key('sfx_zip', there=True)[1:]

    def compute_modules_info(self):
        """
        Deduce the actual list of modules existing within the root teldir,
        identified by matching the directory structure to the template
        teldir\\module_name\\
        Filling the 'MODULES' key in the configuration
        """
        # Get the list of TELEMAC modules
        self.config['MODULES'] = get_telemac_modules(self.config['build'])

    def compute_partel_info(self):
        """
        Get path_parallel: for parallel option
        the parallel dependent command line executables (partel, gretel, ...)
        """
        self.config['PARTEL'] = {}

        if 'par_path' in self.config:
            self.config['PARTEL']['PATH'] = self.config['par_path']
        if 'par_cmdexec' in self.config:
            self.config['PARTEL']['EXEC'] = self.config['par_cmdexec']

    def compute_mpi_info(self):
        """
        Get mpi options for systel
        """
        self.config['MPI'] = {}
        mpi = self.config['MPI']
        if self.has_mpi():
            mpi['EXEC'] = self.config['mpi_cmdexec']
            if 'mpi_infile' in self.config:
                mpi['INFILE'] = self.config['mpi_infile']
            # /!\ defaulting on  the local hostname
            mpi['HOSTS'] = gethostname().split('.')[0]
            if 'mpi_hosts' in self.config:
                if len(self.config['mpi_hosts'].split()) > 0:
                    mpi['HOSTS'] = self.config['mpi_hosts']
            mpi['HOSTFILE'] = 'MPI_HOSTFILE'

    def compute_hpc_info(self):
        """
        Get hpc options from systel
        """
        self.config['HPC'] = {}
        hpc = self.config['HPC']
        if 'hpc_cmdexec' in self.config:
            hpc['EXCODE'] = self.config['hpc_cmdexec']
            if 'hpc_stdin' in self.config:
                hpc['STDIN'] = ['HPC_STDIN', self.config['hpc_stdin']\
                           .replace(r'\n', '\n')]
        if 'hpc_runcode' in self.config:
            hpc['PYCODE'] = self.config['hpc_runcode']
            if 'hpc_stdin' in self.config:
                hpc['STDIN'] = ['HPC_STDIN', self.config['hpc_stdin']\
                           .replace(r'\n', '\n')]
        if 'hpc_depend' in self.config:
            hpc['DEPEND'] = self.config['hpc_depend']

    def compute_execution_info(self):
        """
        Extract all the information required for the launch and execution
        of TELEMAC based on one CAS file, for each configuration
        """
        self.compute_modules_info()

        self.compute_partel_info()

        self.compute_mpi_info()

        self.compute_hpc_info()

        self.compute_zip_info()

    def compute_compact_info(self):
        """
        Extract information for compactTELEMAC
        """
        self.compute_modules_info()

        self.compute_zip_info()

    def compute_vnv_info(self):
        """
        Extract all the information required for the validation
        of the relevant modules for each configuration
        The principal assumption is that the validation cases are
        either under:
          + val_root\\*
          + teldir\\examples\\module\\val_root\\*
        If the 'val_root' key is not in the config, the default
        path is assumed to be based on the second option
        """
        self.compute_modules_info()

        self.config['VALIDATION'] = {}

        # Get validation: user list of module and there associated directories
        # in which 'system' means all existing modules,
        # and in which 'update' means a continuation,
        #     ignoring previously completed runs
        # and in which 'clean' means a re-run of all validation tests
        val_root = self.get_val_root()
        _, examples, _ = next(walk(val_root))

        user_modules = parse_user_modules(self.config['modules'], self.config['MODULES'])

        # Remove python3 module if we are not in system or if no explicitely given
        if not (
            'system' in self.config['modules']
            or 'python3' in self.config['modules']
        ):
            examples.remove('python3')

        # Remove modules that are not in the configuration
        for mod in list(examples):
            if mod not in user_modules and mod in self.config['MODULES']:
                examples.remove(mod)

        for mod in examples:
            val_dir = path.join(val_root, mod)
            val_mod = get_files_validation_telemac(val_dir)
            if val_mod != {}:
                self.config['VALIDATION'].update(\
                     {mod: {'path': path.realpath(val_dir)}})
                self.config['VALIDATION'][mod].update(val_mod)

        self.compute_partel_info()

        self.compute_mpi_info()

        self.compute_hpc_info()

        self.compute_zip_info()

    def compute_doxy_info(self):
        """
        Extract all the information required for
        the Documentation of TELEMAC preparing for Doxygen
        """
        # Get destination doxydocs: ...
        self.get_config_key('doxydocs', there=True, empty=True)
        # Get doxygen command: ...
        self.get_config_key('cmd_doxygen', there=True, empty=True)

        self.compute_modules_info()

        # Get the user list of modules in which 'system' means all existing
        # modules
        user_modules = parse_user_modules(self.config['modules'], self.config['MODULES'])
        for mod in user_modules:
            if mod not in self.config["MODULES"]:
                raise TelemacException(
                    f'\nThe following module does not exist: {mod}\n'
                )
        for mod in user_modules:
            if mod not in self.config['MODULES']:
                mod_idx = self.config['COMPILER']['MODULES'].index(mod)
                del self.config['COMPILER']['MODULES'][mod_idx]

        self.compute_zip_info()
