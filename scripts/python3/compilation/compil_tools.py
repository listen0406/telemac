r"""@author Sebastien E. Bourban and Noemie Durand

    @brief All the functions around the compilation
"""
# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import re
import shutil
from time import sleep
from os import path, sep, walk, chdir, remove, mkdir, \
    listdir, getcwd
from subprocess import STDOUT, check_output, CalledProcessError
from multiprocessing.sharedctypes import Value, Array
# ~~> dependencies towards other pytel/modules
from utils.files import create_directories, put_file_content, is_newer
from utils.messages import Messages, filter_message
from utils.progressbar import ProgressBar
from compilation.parser_fortran import get_principal_wrap_names, \
                                       refactor_sources, \
                                       trim_tree, scan_sources
from compilation.scan_tools import get_scan_content, put_scan_content
from config import CFGS

# _____                  ___________________________________________
# ____/ General Toolbox /__________________________________________/
#
DEBUG = False

LIST_LIBS = ['api', \
    'telemac3d', \
    'telemac2d', \
    'sisyphe', \
    'nestor', \
    'tomawac', \
    'artemis', \
    'khione', \
    'waqtel', \
    'utils|gretel', \
    'utils|partel', \
    'utils|bief', \
    'utils|parallel', \
    'utils|hermes', \
    'utils|damocles', \
    'utils|special']



def compile_mascaret_dependencies(rebuild, bypass, homeres, xcpts):
    """
    Compile the c file needed by mascaret

    @param rebuild (boolean) If true force to recompile
    @param bypass (boolean) If true error are dismissed
    @param homeres () ???
    @param xcpts (list) Exception handler
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    if cfg['cmd_obj_c'] == '':
        raise Exception("Missing cmd_obj_c in your configuration file "
                        "to compile mascaret C dependencies")

    src_names = []
    src_names.append('Deriv|adstack.c')
    src_names.append('API|cpp|apimascaret.c')


    for src_name in src_names:

        obj_name = src_name.split('|')[-1].replace('.c', '.o')

        src_path = path.join(cfg['root'], 'sources', 'mascaret', \
            *src_name.split('|'))
        obj_path = path.join(cfg['root'], 'builds', cfgname, 'obj', \
            'mascaret', obj_name)

        cmd = cfg['cmd_obj_c'].replace('<srcName>', src_path)
        cmd = cmd.replace('<objName>', obj_path)

        mes = Messages(size=10)
        try:
            if (is_newer(src_path, obj_path) == 1) and rebuild < 2:
                print('        +> There is no need to compile C object')
            else:
                try:
                    _, code = mes.run_cmd(cmd, False)
                except Exception as excpt:
                    raise Exception([filter_message( \
                        {'name':'compile_mascaret_dependencies', \
                            'msg':'something went wrong, I am not sure why.\n' \
                            }, excpt, False)])
                if code != 0:
                    raise Exception([\
                        {'name':'compile_mascaret_dependencies', \
                            'msg':'Could not compile your file adstack' \
                            }])
                print('    - completed: .../sources/mascaret/'+ \
                        src_name.replace('|', '/'))

        except Exception as excpt:
            xcpts.add_messages([filter_message({ \
                'name':'compileTELEMAC::main:\n        +> ' \
                'Could not find the following file' \
                'for compilation: '+path.basename(src_path)+'\n            ' \
                '... so it may have to be removed from the '\
                'following cmdf file: mascaret.cmdf' \
                }, excpt, bypass)])

        homeres['HOMERE_MASCARET']['add'].append((path.dirname(obj_name), \
            obj_name, 'mascaret'))

def create_obj_files(oname, oprog, odict, mes, tasks, bypass, homeres):
    """

    @param oname ???
    @param oprog ???
    @param odcit ???
    @param mes ???
    @param tasks ???
    @param bypass ???
    @param homeres ???

    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    # ~~ Assumes that the source filenames are in lower case ~~~~~~~~
    root, _ = path.splitext(path.basename(oname))

    # ~~ Taggings ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_name = odict['libname'].split('.')[0]
    if homeres[oprog]['lib'] != '':
        lib_name = homeres[oprog]['lib']

    # ~~ Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    obj_dir = odict['path'].replace(path.join(cfg['root'], 'sources'), \
                                   path.join(cfg['root'], 'builds',
                                             cfgname, 'obj'))
    create_directories(obj_dir)
    chdir(obj_dir)

    # ~~ Removes existing objects ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if odict['type'][0] == 'M':
        mod_file = path.join(obj_dir, odict['type'][1] + \
                                      cfg['SYSTEM']['sfx_mod'])
        if path.exists(mod_file):
            remove(mod_file)
    obj_file = path.join(obj_dir, root + cfg['SYSTEM']['sfx_obj'])
    if path.exists(obj_file):
        remove(obj_file)

    # ~~ creation of the module:
    cmd = cfg['MODULES'][lib_name]['xobj']
    incs = cfg['MODULES'][lib_name]['incs']
    cmd = cmd.replace('<incs>', incs)
    mods = ''
    if homeres[oprog]['lib'] != '':
        for ones in homeres[oprog]['deps']:
            mod = ones.split('.')[0]
            mods += cfg['MODULES'][lib_name]['mods'] \
                          .replace('<config>', \
                path.join(cfg['MODULES'][mod]['path'], \
                '.'+homeres[oprog]['lib'])) \
                .replace(path.join(cfg['root'], 'sources'), \
                path.join(cfg['root'], 'builds', cfgname, 'obj')) \
                + ' '
    else:
        for ones in homeres[oprog]['deps']:
            mod = ones.split('.')[0]
            mods = mods + \
                cfg['MODULES'][lib_name]['mods'] \
                .replace('<config>', cfg['MODULES'][mod]['path']) \
                .replace(path.join(cfg['root']+sep+'sources'), \
                path.join(cfg['root'], 'builds', cfgname, 'obj')) + ' '

    cmd = cmd.replace('<mods>', mods)
    cmd = cmd.replace('<f95name>', path.join(odict['path'], oname))
    cmd = cmd.replace('<config>', obj_dir).replace('<root>', cfg['root'])

    if DEBUG:
        print(cmd)
    # ~~> remove gosts
    out = mes.clean_cmd(tasks)
    _ = mes.start_cmd(tasks, \
        (cmd.encode('utf-8'), bypass, Array('c', b' '*10000), Value('i', 0)), \
        path.join(odict['path'], oname) \
        .replace(path.dirname(cfg['root']), '...'))
    if odict['type'][0] == 'M':
        out.extend(mes.flush_cmd(tasks))
    # ~~> and remove .f from obj_list
    odict['time'] = 1
    return out

def create_lib_files(lname, lmdul, lprog, mprog, mes, tasks,
                     bypass, homeres):
    # ~~ Assumes that all objects are in <config> ~~~~~~~~~~~~~~~~~~~
    # /!\ why path.basename(lname) ?
    # lname takes the successive values of homeres[lprog]['deps']
    #     so it can be passive.solve
    # lmdul is passive
    # lprog is passive.solve
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]

    # ~~ Taggings ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_name = lname.split('.')[0]
    if lname == lprog:
        lib_name = lmdul

    # ~~ May not wish to go the extra mile ~~~~~~~~~~~~~~~~~~~~~~~~~~
    cmd = cfg['MODULES'][lmdul]['xlib']
    if cmd == '':
        return True

    # ~~ Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    obj_dir = cfg['MODULES'][lib_name]['path'] \
        .replace(path.join(cfg['root'], 'sources'), \
        path.join(cfg['root'], 'builds', cfgname, 'obj'))
    chdir(obj_dir)
    lib_dir = path.join(cfg['root'], 'builds', cfgname, 'lib')
    create_directories(lib_dir)

    # ~~ Lists all dependent libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_files = ''
    for lib in homeres[lprog]['deps'][:homeres[lprog]['deps'].index(lname)]:
        l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            lib+'4'+mprog+cfg['SYSTEM']['sfx_lib'])
        if not path.exists(l):
            raise Exception([{'name':'create_lib_files', \
                'msg':'Library missing:\n        '+l}])
        lib_files = l + ' ' + lib_files

    # ~~ Add external libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if 'libs' in cfg['MODULES'][lmdul]:
        lib_files = lib_files + cfg['MODULES'][lmdul]['libs']

    # lib_file is now created directly within prg[0]'s directory
    # - /!\ hopefuly, the directory exists
    if lmdul == lib_name:
        lib_file = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            mprog + cfg['SYSTEM']['sfx_lib'])
    else:
        lib_file = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            lib_name+'4'+mprog + cfg['SYSTEM']['sfx_lib'])

    # ~~ Lists all objects ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    obj_files = ''
    for pth, obj, lib in homeres[lprog]['add']:
        obj = path.splitext(path.join(pth, obj))[0] \
            .replace(path.join(cfg['root'], 'sources'), \
            path.join(cfg['root'], 'builds', cfgname, 'obj')) \
            .replace(obj_dir, '.') \
            + cfg['SYSTEM']['sfx_obj']
        if lib == lname:
            obj_files = obj_files + (obj+' ')
    for pth, obj, lib in homeres[lprog]['tag']:
        obj = path.splitext(path.join(pth, obj))[0] \
            .replace(path.join(cfg['root'], 'sources'), \
            path.join(cfg['root'], 'builds', cfgname, 'obj')) \
            .replace(obj_dir, '.') \
            +cfg['SYSTEM']['sfx_obj']
        if lib == lname:
            obj_files = obj_files + obj + ' '

    # ~~ is linkage necessary ? ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if cfg['COMPILER']['REBUILD'] > 0 and \
        cfg['COMPILER']['REBUILD'] < 2 \
        and path.exists(lib_file):
        remove(lib_file)

    if path.exists(lib_file):
        refresh = False
        for obj in obj_files.split():
            refresh = refresh or (is_newer(obj, lib_file) == 0) \
                or (not path.exists(obj))
        if refresh:
            remove(lib_file)
    if path.exists(lib_file):
        return True

    # ~~ creation of the librairies
    cmd = cmd.replace('<libs>', lib_files)
    if lprog == 'HOMERE_MASCARET':
        cmd = cmd.replace('<objs>', '*.o')
    else:
        cmd = cmd.replace('<objs>', obj_files)
    cmd = cmd.replace('<libname>', lib_file)

    if DEBUG:
        print(cmd)
    mes.start_cmd(tasks, \
        (cmd.encode('utf-8'), bypass, Array('c', b' '*10000), Value('i', 0)), \
        lib_file.replace(path.dirname(cfg['root']), '...'))
    return False

def create_exe_files(ename, emdul, eprog, mes, bypass, homeres):

    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    # ~~ Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_dir = path.join(cfg['root'], 'builds', cfgname, 'lib')
    obj_dir = cfg['MODULES'][emdul]['path'] \
        .replace(path.join(cfg['root'], 'sources'), \
        path.join(cfg['root'], 'builds', cfgname, 'obj'))
    # this is because of the aggregation of the local objects
    # within the executable project
    chdir(obj_dir)
    exe_dir = path.join(cfg['root'], 'builds', cfgname, 'bin')
    create_directories(exe_dir)

    # ~~ Command line ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    cmd = cfg['MODULES'][emdul]['xexe']

    # ~~ Executables ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    exe_file = path.join(exe_dir, eprog + cfg['SYSTEM']['sfx_exe'])
    if '<exename>' in cfg['MODULES'][emdul]['xexe']:
        cmd = cmd.replace('<exename>', exe_file)\
            .replace('<config>', lib_dir)\
            .replace('<root>', cfg['root'])
    obj_cmd = path.join(obj_dir, eprog + '.cmdo')
    exe_cmd = path.join(lib_dir, eprog + '.cmdx')

    # ~~ Lists all system libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_files = ''
    # /!\ [1:] to create the exe from local objs.
    for lib in homeres[ename]['deps'][:len(homeres[ename]['deps'])-1]:
        l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            lib+'4'+eprog+cfg['SYSTEM']['sfx_lib'])
        if not path.exists(l):
            raise Exception([{'name':'create_exe_files', \
                'msg':'Library missing:\n        '+l}])
        lib_files = l + ' ' + lib_files
    for lib in cfg['ADDONES']:
        for fli in cfg['ADDONES'][lib]:
            ones = lib+'.'+path.splitext(fli)[0]
            if not ones in homeres:
                raise Exception([{'name':'create_exe_files', \
                    'msg':'You may have forgotten to rescan for: ' \
                    +ones+' not in homeres (' \
                    +repr(homeres.keys())}])
            for one in homeres[ones]['deps'][:len(homeres[ones]['deps'])-1]:
                l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
                    one+'4'+ones+cfg['SYSTEM']['sfx_lib'])
                if not path.exists(l):
                    raise Exception([{'name':'create_exe_files', \
                        'msg':'Added library missing:\n        '+l}])
                lib_files = l + ' ' + lib_files
            l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
                ones+cfg['SYSTEM']['sfx_lib'])
            if not path.exists(l):
                raise Exception([{'name':'create_exe_files', \
                    'msg':'Library missing:\n        '+l}])
            lib_files = l + ' ' + lib_files
    lib = homeres[ename]['deps'][len(homeres[ename]['deps'])-1]
    if lib == emdul:
        lib_file = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            eprog+cfg['SYSTEM']['sfx_lib'])
    else:
        lib_file = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            lib+'4'+eprog+cfg['SYSTEM']['sfx_lib'])
    if not path.exists(lib_file):
        raise Exception([{'name':'create_exe_files', \
            'msg':'Library missing:\n        '+lib_file}])

    # ~~ Add external libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if 'libs' in cfg['MODULES'][emdul]:
        lib_files = lib_files + cfg['MODULES'][emdul]['libs']

    # ~~ Lists local objects ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    obj_files = ''
    for pth, obj, lib in homeres[ename]['add']:
        root, _ = path.splitext(path.basename(path.join(pth, obj)))
        obj_name = path.basename(obj).lower()+cfg['SYSTEM']['sfx_obj']
        if lib == emdul and obj_name  not in obj_files.split():
            obj_file = root.lower()+cfg['SYSTEM']['sfx_obj']
            if not path.exists(obj_file):
                raise Exception([{'name':'create_exe_files', \
                    'msg':'Object missing:\n        '+obj_file}])
            obj_files = obj_files + obj_file + ' '

    for pth, obj, lib in homeres[ename]['tag']:
        root, _ = path.splitext(path.basename(path.join(pth, obj)))
        obj_name = path.basename(obj).lower()+cfg['SYSTEM']['sfx_obj']
        if lib == emdul and obj_name not in obj_files.split():
            obj_file = root.lower()+cfg['SYSTEM']['sfx_obj']
            if not path.exists(obj_file):
                raise Exception([{'name':'create_exe_files', \
                    'msg':'Object missing:\n        '+obj_file}])
            obj_files = obj_files + obj_file +' '

    # ~~ is executable necessary ? ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if path.exists(exe_file):
        if cfg['COMPILER']['REBUILD'] > 0 and cfg['COMPILER']['REBUILD'] < 3:
            remove(exe_file)
    if path.exists(exe_file):
        if cfg['COMPILER']['REBUILD'] > 2 or cfg['COMPILER']['REBUILD'] == 0:
            refresh = False
            for obj_file in obj_files.split():
                refresh = refresh or (is_newer(obj_file, exe_file) == 0)
            for l in lib_files.split():
                # Only checks the telemac libraries
                if l.find(path.join(cfg['root'], 'builds',
                                    cfgname, 'lib')) != -1:
                    refresh = refresh or (is_newer(l, exe_file) == 0)
            if refresh:
                remove(exe_file)
    if path.exists(exe_file):
        return True

    # ~~ creation of the exe (according to makefile.wnt + systel.ini):
    cmd = cmd.replace('<libs>', lib_files)
    if ename == 'HOMERE_MASCARET':
        cmd = cmd.replace('<objs>', '*.o')
    else:
        cmd = cmd.replace('<objs>', obj_files)

    xocmd = cfg['MODULES'][emdul]['xobj']
    xocmd = xocmd.replace('<incs>', cfg['MODULES'][emdul]['incs'])
    mods = ''
    for mod in homeres[ename]['deps']:
        mods = mods + cfg['MODULES'][emdul]['mods'] \
            .replace('<config>', cfg['MODULES'][mod]['path']) \
            .replace(path.join(cfg['root'], 'sources'), \
            path.join(cfg['root'], 'builds', cfgname, 'obj')) \
            + ' '
    xocmd = xocmd.replace('<mods>', mods)
    # <> ... still to be replaced
    xocmd = xocmd.replace('<config>', lib_dir) \
        .replace('<root>', cfg['root'])

    lib_files = lib_file + ' ' + lib_files
    xecmd = cfg['MODULES'][emdul]['xexe']
    xecmd = xecmd.replace('<libs>', lib_files)
    # Special keyword for nag with ', ' separating the libraries
    xecmd = xecmd.replace('<libsnag>', lib_files.replace(' ', ','))
    # <exename> and <objs> ... still to be replaced
    xecmd = xecmd.replace('<config>', lib_dir).replace('<root>', cfg['root'])

    if DEBUG:
        print(cmd)
    try:
        tail, code = mes.run_cmd(cmd, bypass)
        if tail != b'':
            if path.exists(obj_cmd):
                remove(obj_cmd)
            if path.exists(exe_cmd):
                remove(exe_cmd)
    except Exception as excpt:
        if path.exists(obj_cmd):
            remove(obj_cmd)
        if path.exists(exe_cmd):
            remove(exe_cmd)
        raise Exception([filter_message( \
            {'name':'create_exe_files', \
                'msg':'Could not link your executable. ' \
                'Please verify your external library installation' \
                ' or the python script itself.'}, excpt, bypass)])
    if code != 0:
        if path.exists(obj_cmd):
            remove(obj_cmd)
        if path.exists(exe_cmd):
            remove(exe_cmd)
        raise Exception([ \
            {'name':'create_exe_files', \
                'msg':'something went wrong, I am not sure why (runcode=' \
                +str(code)+').\n        '+tail}])
    print('    - created ' + exe_file.replace(path.dirname(cfg['root']), '...'))

    # ~~> Make the keys portable (no full path)
    for k in cfg['TRACE']:
        xocmd = xocmd.replace(cfg['TRACE'][k], '['+k+']')
        xecmd = xecmd.replace(cfg['TRACE'][k], '['+k+']')
    put_file_content(obj_cmd, [xocmd])
    put_file_content(exe_cmd, [xecmd])

    return False

def create_pyd_files(yname, yfile, ymdul, yprog, mes, bypass, homeres):

    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    # ~~ Directories ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_dir = path.join(cfg['root'], 'builds', cfgname, 'lib')
    pyd_dir = path.join(cfg['root'], 'builds', cfgname, 'bin')
    create_directories(pyd_dir)
    chdir(pyd_dir)

    # ~~ Command line ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    cmd = cfg['MODULES'][ymdul]['xpyd']

    # ~~ Python module ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if 'sfx_pyd' not in cfg['SYSTEM']:
        raise Exception([{'name':'create_pyd_files', \
            'msg':'suffix extension missing from your ' \
            'configuration file (just add sfx_pyd:.pyd)'}])
    pyd_file = path.join(pyd_dir, yprog + cfg['SYSTEM']['sfx_pyd'])
    if '<pydname>' in cfg['MODULES'][ymdul]['xpyd']:
        cmd = cmd.replace('<pydname>', yprog) \
            .replace('<config>', lib_dir) \
            .replace('<root>', cfg['root'])
    # ~~~
    f95_file = path.join(cfg['MODULES'][ymdul]['path'], yfile)
    if '<>' in cfg['MODULES'][ymdul]['xpyd']:
        cmd = cmd.replace('<f95name>', f95_file)

    # ~~ Lists all system libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    lib_files = ''
    # /!\ [1:] to create the exe from local objs.
    for lib in homeres[yname]['deps'][:len(homeres[yname]['deps'])-1]:
        l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
            lib+'4'+yprog+cfg['SYSTEM']['sfx_lib'])
        if not path.exists(l):
            raise Exception([{'name':'create_pyd_files', \
                'msg':'Library missing:\n        '+l}])
        lib_files = l + ' ' + lib_files
    for lib in cfg['ADDONES']:
        for fli in cfg['ADDONES'][lib]:
            ones = lib+'.'+path.splitext(fli)[0]
            if not ones in homeres:
                raise Exception([{'name':'create_pyd_files', \
                    'msg':'You may have forgotten to rescan for: ' + \
                    ones+' not in homeres (' + \
                    repr(homeres.keys())}])
            for one in homeres[ones]['deps'][:len(homeres[ones]['deps'])-1]:
                l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
                    one+'4'+ones+cfg['SYSTEM']['sfx_lib'])
                if not path.exists(l):
                    raise Exception([{'name':'create_pyd_files', \
                        'msg':'Added library missing:\n        '+l}])
                lib_files = l + ' ' + lib_files
            l = path.join(cfg['root'], 'builds', cfgname, 'lib', \
                ones+cfg['SYSTEM']['sfx_lib'])
            if not path.exists(l):
                raise Exception([{'name':'create_pyd_files', \
                    'msg':'Library missing:\n        '+l}])
            lib_files = l + ' ' + lib_files
    lib = homeres[yname]['deps'][len(homeres[yname]['deps'])-1].split('.')[0]
    lib_file = path.join(cfg['root'], 'builds', cfgname, 'lib', \
        yprog+cfg['SYSTEM']['sfx_lib'])
    if not path.exists(lib_file):
        raise Exception([{'name':'create_pyd_files', \
            'msg':'Library missing:\n        '+lib_file}])

    # ~~ Add external libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if 'libs' in cfg['MODULES'][ymdul]:
        lib_files = lib_files + cfg['MODULES'][ymdul]['libs']

    # ~~ Lists local objects ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    obj_files = ''
    for obj, lib in homeres[yname]['add']:
        root, _ = path.splitext(path.basename(obj))
        if lib == ymdul and\
            obj.lower()+cfg['SYSTEM']['sfx_obj'] not in obj_files.split():
            obj_file = root.lower()+cfg['SYSTEM']['sfx_obj']
            if not path.exists(obj_file):
                raise Exception([{'name':'create_pyd_files', \
                    'msg':'Object missing:\n        '+obj_file}])
            obj_files = obj_files + obj_file + ' '
    #if obj_files.strip() == '' and path.exists(exe_file): return True
    for obj, lib in homeres[yname]['tag']:
        obj_name = (path.basename(obj)).lower()+cfg['SYSTEM']['sfx_obj']
        if lib == ymdul and obj_name not in obj_files.split():
            if not path.exists(obj_name):
                raise Exception([{'name':'create_pyd_files', \
                    'msg':'Object missing:\n        '+obj_name}])
            obj_files = obj_files + obj_name +' '
    # ~~ Lists local files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    # ~~ is executable necessary ? ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if path.exists(pyd_file):
        if cfg['COMPILER']['REBUILD'] > 0 and cfg['COMPILER']['REBUILD'] < 3:
            remove(pyd_file)
    if path.exists(pyd_file):
        if cfg['COMPILER']['REBUILD'] > 2 or cfg['COMPILER']['REBUILD'] == 0:
            refresh = False
            for obj_file in obj_files.split():
                refresh = refresh or (is_newer(obj_file, pyd_file) == 0)
            for l in lib_files.split():
                # Only checks the telemac libraries
                if l.find(path.join(cfg['root'], 'builds',
                                    cfgname, 'lib')) != -1:
                    refresh = refresh or (is_newer(l, pyd_file) == 0)
            if refresh:
                remove(pyd_file)
    if path.exists(pyd_file):
        return True

    # ~~ creation of the exe
    cmd = cmd.replace('<libs>', lib_files.strip())
    cmd = cmd.replace('<objs>', obj_files.strip())

    cmd = cmd.replace('<incs>', cfg['MODULES'][ymdul]['incs'].strip())
    mods = ''
    for mod in homeres[yname]['deps'][:-1]:
        mods = cfg['MODULES'][ymdul]['mods'] \
            .replace('<config>', \
            cfg['MODULES'][mod.split('.')[0]]['path'] \
            .replace(path.join(cfg['root'], 'sources'), \
            path.join(cfg['root'], 'builds', cfgname, 'obj'))) \
            + ' ' + mods
    cmd = cmd.replace('<mods>', mods.strip())

    lib_files = lib_file + ' ' + lib_files

    if DEBUG:
        print(cmd)
    try:
        tail, code = mes.run_cmd(cmd, False)
    except Exception as excpt:
        raise Exception([filter_message( \
            {'name':'create_pyd_files', \
                'msg':'Could not link your executable. ' \
                'Please verify your external library installation ' \
                'or the python script itself.'}, excpt, bypass)])
    if code != 0:
        raise Exception([{'name':'create_pyd_files', \
            'msg':'something went wrong, I am not sure ' \
            'why (runcode='+str(code)+').\n        '+tail}])
    print('    - created ' + pyd_file.replace(path.dirname(cfg['root']), '...'))

    return False

def mycopy(src, dst):
    """
    Custom copy that will remove the destination first if it is there
    @param src The file to copy
    @param dst The destiantion where to copy the file
    """
    if path.exists(dst):
        remove(dst)
    shutil.copy(src, dst)

def get_api_incs_flags():
    """
    Retuns the string for incs_flags for api

    @param cfgs Configuration structure
    @param cfgname Name of the configuration

    @returns the string
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    api_dir = path.join(cfg['root'], 'builds', cfgname, 'wrap_api')

    incs_flags = cfg.get('incs_all', '') \
        .replace('<root>', cfg['root']) \
        .replace('\n', ' ')
    incs_flags += ' -I'+api_dir+sep+'include'

    return incs_flags

def get_api_ld_flags(static):
    """
    Retuns the string for ld_flags for api

    @param cfgs Configuration structure
    @param cfgname Name of the configuration
    @param static If true libraries are considered static

    @returns the string
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    api_dir = path.join(cfg['root'], 'builds', cfgname, 'wrap_api')

    ld_flags = cfg['libs_all'] \
        .replace('<root>', cfg['root']) \
        .replace('\n', ' ')
    # Adding library path
    if not static:
        ld_flags += ' -L'+api_dir+sep+'lib '

    lib_ext = cfg['sfx_lib']
    # Adding list of libraries
    for lib_name in LIST_LIBS:
        lib = lib_name.split('|')[-1]
        if static:
            ld_flags += api_dir+sep+lib+lib_ext+" "
        else:
            ld_flags += "-l"+lib+" "

    return ld_flags

def compile_princi_lib(princi_file, incs_flags, ld_flags):
    """
        Compiling user fortran as a library

        @param user_fortran Name of the user_fortran
        @param cfgname Name of the configuration
        @param cfgs Configuration structure
        @param incs_flags Include flags for compilation
        @param ld_flags Linking flags for compilation
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    if not path.exists(princi_file):
        raise Exception([{ \
            'name':'compile_princi_lib', \
            'msg':'could not find your FORTRAN: '+princi_file}])

    user_fortran = []
    # in case of a folder getting list of files
    if path.isdir(princi_file):
        list_files = listdir(princi_file)
        for fle in list_files:
            if re.match("^m[0-9]+.*", fle) and \
                fle.lower().endswith((".f", ".f90")):
                user_fortran.append(path.join(princi_file, fle))
        # Adding the other files
        for fle in list_files:
            if fle not in user_fortran and \
                fle.lower().endswith((".f", ".f90")):
                user_fortran.append(path.join(princi_file, fle))
    else:
        user_fortran = [princi_file]
    # Building linking commands
    command = cfg['cmd_lib'] \
        .replace('<libname>', "libuser_fortran" + cfg['sfx_lib']) \
        .replace('<objs>', ' '.join(user_fortran))
    command += ' ' + incs_flags + ' ' + ld_flags

    mes = Messages(size=10)
    try:
        tail, code = mes.run_cmd(command, False)
    except Exception as execpt:
        raise Exception([filter_message( \
            {'name':'compile_princi_lib', \
                'msg':'something went wrong for no reason. \
                Please verify your compiler installation.' \
                }, execpt, False)])
    if code != 0:
        raise Exception([{ \
            'name':'compile_princi_lib', \
            'msg':'could not compile your FORTRAN \
            (runcode='+str(code)+').\n        '+tail}])

def copy_src_api(api_dir, src_list, src_dir):
    """
    Copying sources in src_list from src_dir in api folder renaming them in .f90
    And build a string containing list of names

    @param api_dir Path to the api directory
    @param src_list List of files to copy
    @param src_dir Path of the sources

    @returns String containing list of new names for f2py
    """

    source = ''
    for src in src_list:
        root, _ = path.splitext(src)
        # Copying source in wrap_api folder and
        # changin extension into .f90
        mycopy(path.join(src_dir, src), \
            path.join(api_dir, 'src', root+'.f90'))
        # Building list of sources
        source += path.join(api_dir, 'src', root+'.f90') + ' '

    return source

def generate_api():
    """
    Builds the structure for an Python API

    @param cfgs List of configurations info
    @param cfgname Name of the configuration for which we compile the API

    @returns source list for api and for hermes
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]

    api_dir = path.join(cfg['root'], 'builds', cfgname, 'wrap_api')
    lib_dir = path.join(cfg['root'], 'builds', cfgname, 'lib')
    obj_dir = path.join(cfg['root'], 'builds', cfgname, 'obj')
    if not path.exists(api_dir):
        mkdir(api_dir)
        mkdir(api_dir+sep+'lib')
        mkdir(api_dir+sep+'src')
        mkdir(api_dir+sep+'include')
    # Copying libraries
    dyn_ext = cfg['sfx_lib']
    for lib in LIST_LIBS:
        lib_name = lib.split('|')[-1]
        lib_name_tel = lib_name+'4api'+dyn_ext
        if lib == 'api':
            lib_name_tel = 'api'+dyn_ext
        mycopy(path.join(lib_dir, lib_name_tel), \
            path.join(api_dir, 'lib', 'lib'+lib_name+dyn_ext))

    # Copying Modules
    for root, _, files in walk(obj_dir):
        for ffile in files:
            if ffile.endswith("mod"):
                mycopy(path.join(root, ffile), \
                    path.join(api_dir, 'include', ffile))

    # Copying sources for t3d, t2d, art and sis
    src_list = []
    src_list.append("api_handle_var_t3d.f")
    src_list.append("api_handle_var_t2d.f")
    src_list.append("api_handle_var_sis.f")
    src_list.append("api_handle_var_art.f")
    src_list.append("api_handle_var_wac.f")
    src_list.append("api_handle_error.f")
    src_list.append("api_interface.f")
    src_dir = path.join(cfg['root'], 'sources', 'api')
    source_api = copy_src_api(api_dir, src_list, src_dir)
    # Copying sources for hermes
    src_list = []
    src_list.append("close_bnd.f")
    src_list.append("close_mesh.f")
    src_list.append("get_bnd_connectivity.f")
    src_list.append("get_bnd_ipobo.f")
    src_list.append("get_bnd_nelem.f")
    src_list.append("get_bnd_npoin.f")
    src_list.append("get_bnd_numbering.f")
    src_list.append("get_bnd_value.f")
    src_list.append("get_bnd_color.f")
    src_list.append("get_data_ntimestep.f")
    src_list.append("get_data_nvar.f")
    src_list.append("get_data_time.f")
    src_list.append("get_data_value.f")
    src_list.append("get_data_var_list2.f")
    src_list.append("get_mesh_connectivity.f")
    src_list.append("get_mesh_coord.f")
    src_list.append("get_mesh_date.f")
    src_list.append("get_mesh_dimension.f")
    src_list.append("get_mesh_l2g_numbering.f")
    src_list.append("get_mesh_nelem.f")
    src_list.append("get_mesh_nplan.f")
    src_list.append("get_mesh_npoin.f")
    src_list.append("get_mesh_npoin_per_element.f")
    src_list.append("get_mesh_nptir.f")
    src_list.append("get_mesh_title.f")
    src_list.append("open_bnd.f")
    src_list.append("open_mesh.f")
    src_list.append("set_bnd.f")
    src_list.append("set_mesh.f")
    src_list.append("set_header.f")
    src_list.append("add_data.f")
    src_list.append("transfer_group_info.f")
    src_dir = path.join(cfg['root'], 'sources', 'utils', 'hermes')
    source_hermes = copy_src_api(api_dir, src_list, src_dir)

    return source_api, source_hermes

def compile_api_f2py(name, api_dir, source_list, skip_source, \
    ld_flags, f2py_name, fcompiler, compiler, silent, f2py_opt=''):
    """
    Running f2py to generate Python wrapper

    @param name Name of the wrapper
    @param api_dir Path to the api folder
    @param source_list List of source for the api
    @param skip_source List of function to skip
    @param ld_flags Linking flags
    @param f2py_name Name of the f2py executable (f2py by default)
    @param fcompiler Name of the fortran compiler
    @param compiler Name of the c compiler
    @param silent If True f2py is run in silent mode
    @param f2py_opt Addtional options passed to f2py (option --opt)
    """

    # Generating Py wrapper using f2py
    pyf_file = path.join(api_dir, 'lib', name+'.pyf')
    if path.exists(pyf_file):
        remove(pyf_file)
    if skip_source != '':
        skip_source = 'skip: ' + skip_source + ' :'
    # First step of call to f2py
    cmd = '{} --quiet -h {} -m _{} {} {}' \
        .format(f2py_name, pyf_file, name, source_list, skip_source)
    if DEBUG:
        print(cmd)
    try:
        output = check_output(cmd, shell=True, stderr=STDOUT)
    except CalledProcessError as execpt:
        raise Exception('Error during first part of f2py for {} {} \n'
                        '{}'.format(name, execpt.returncode, execpt.output))
    if not silent:
        print(output)
    print("    ~> First part of f2py for {} passed".format(name))

    pwd = getcwd()
    chdir(path.join(api_dir, 'lib'))
    if compiler != '':
        compile_cmd = "--compiler="+compiler
    else:
        compile_cmd = ''

    # Second step of call to f2py
    cmd = '{f2py_name} --quiet -c {pyf_file} --fcompiler={fcompiler} '\
          '{compile_cmd} --opt="{f2py_opt}" -I{include} {ld_flags} ' \
        .format(f2py_name=f2py_name,
                pyf_file=path.basename(pyf_file),
                fcompiler=fcompiler,
                compile_cmd=compile_cmd,
                include=path.join(api_dir, 'include'),
                ld_flags=ld_flags,
                f2py_opt=f2py_opt)
    try:
        output = check_output(cmd, shell=True, stderr=STDOUT)
    except CalledProcessError as execpt:
        raise Exception('Error during second part of f2py for {} {} \n'
                        '{}'.format(name, execpt.returncode, execpt.output))
    if not silent:
        print(output)
    print("    ~> Second part of f2py of %s passed"%name)
    chdir(pwd)

def compile_api_files(silent, static=False):
    """
    Compiling the APIs for Telemac-Mascaret

    @param cfgs List of configurations info
    @param cfgname Name of the configuration for which we compile the API
    @param static If true libraries are considered static
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    print('\nCompiling the API \n'+'~'*72+'\n')

    source_api, source_hermes = generate_api()
    print("    ~> Wrap_api built")

    skip_source = 'get_boolean_t2d_d get_double_t2d_d '
    skip_source += 'get_integer_t2d_d get_string_t2d_d '
    skip_source += 'get_var_size_t2d_d set_boolean_t2d_d set_double_t2d_d '
    skip_source += 'set_integer_t2d_d set_string_t2d_d '
    skip_source += 'get_boolean_sis_d get_double_sis_d '
    skip_source += 'get_integer_sis_d get_string_sis_d '
    skip_source += 'get_var_size_sis_d set_boolean_sis_d set_double_sis_d '
    skip_source += 'set_integer_sis_d set_string_sis_d '
    skip_source += 'get_boolean_t3d_d get_double_t3d_d '
    skip_source += 'get_integer_t3d_d get_string_t3d_d '
    skip_source += 'get_var_size_t3d_d set_boolean_t3d_d set_double_t3d_d '
    skip_source += 'set_integer_t3d_d set_string_t3d_d '
    skip_source += 'get_boolean_art_d get_double_art_d '
    skip_source += 'get_integer_art_d get_string_art_d '
    skip_source += 'get_var_size_art_d set_boolean_art_d set_double_art_d '
    skip_source += 'set_integer_art_d set_string_art_d '
    skip_source += 'get_boolean_wac_d get_double_wac_d '
    skip_source += 'get_integer_wac_d get_string_wac_d '
    skip_source += 'get_var_size_wac_d set_boolean_wac_d set_double_wac_d '
    skip_source += 'set_integer_wac_d set_string_wac_d '
    ld_flags = get_api_ld_flags(static)
    api_dir = path.join(cfg['root'], 'builds', cfgname, 'wrap_api')
    compiler = cfg.get('pyd_compiler', '')
    if 'pyd_fcompiler' not in cfg:
        raise Exception("Missing keyword pyd_fcompiler in configuration file")
    fcompiler = cfg['pyd_fcompiler']
    f2py_name = cfg.get('f2py_name', 'f2py')
    f2py_opt = cfg.get("f2py_opt", '')

    print("    ~> Compiling Modules api")
    compile_api_f2py('api', api_dir, source_api, skip_source, ld_flags,
                     f2py_name, fcompiler, compiler, silent, f2py_opt=f2py_opt)
    print("    ~> Compiling hermes api")
    compile_api_f2py('hermes', api_dir, source_hermes, '',
                     ld_flags, f2py_name, fcompiler, compiler, silent)

def update_cmdf(bypass, cleanup):
    """
    Update the cmdf file by doing a scan of the sources

    @param bypass If True Exception are bypassed
    @param cleanup If True cmdf are removed and rewritten
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    # ~~ Scans all source files to build a relation database ~~~~~~~~~~
    # TODO: parallelistaion of the scan_sources
    fic, _, _, _, _, top, _, whocallswho = scan_sources(cfgname, cfg, bypass)

    # ~~ Builds the Call Tree for each tree top ~~~~~~~~~~~~~~~~~~~~~~~
    homeres = {}
    print('\nUpdating your cmdf file for compilation without scan\n'
          + '~' * 72 + '\n')
    # ~~> top
    # has the shape of a dictionary file, where the entry key is the
    # name of a main program (e.g. SPLITSEL, HOMERE_PARTEL...)
    # and where the value are single cell array with the name
    # of the lib
    # the main program depends upon (e.g. ['splitsel'], ['partel']...)
    for item in top:
        # TODO: check whether you can expect more than one
        # element in top[item]
        for ones in top[item]:
            mod = ones.split('.')[0]
            # ~~> filtering unwanted modules
            if mod not in cfg['COMPILER']['MODULES']:
                continue
            # ~~> for each of those, you are expected to write a cmdf
            #    file, which will be used to compile that particular
            #    top of the tree and its dependencies.
            print('        +> ' + item + ' (' + ones + ')')

            # ~~ Builds the Call Tree for each main program ~~~~~~~~~~~
            rebuild = cfg['COMPILER']['REBUILD']
            maksystel = {'list': [], 'deps': []}
            maksystel['deps'] = trim_tree(item, ones, whocallswho,
                                          rebuild, maksystel)
            homeres[ones] = maksystel
            # ~~ Prepare the cmdf file to avoid future scans ~~~~~~~~~~
            for_dir = whocallswho[ones]['path']
            if mod in cfg['ADDONES']:
                for_dir = whocallswho[ones]['path']
                for_cmd = path.join(for_dir, ones + '.cmdf')
            elif 'homere' in item.lower() or 'systeme' in item.lower():
                for_cmd = path.join(for_dir,
                                    '_'.join((item.lower())
                                             .split('_')[1:]) + '.cmdf')
            else:
                for_cmd = path.join(for_dir, item.lower() + '.cmdf')
            # /!\ 'name' defines the name of the executable
            exe_name = path.splitext(path.basename(for_cmd))[0]
            file_list = {'general': {'path': whocallswho[ones]['path'],
                                     'name': exe_name,
                                     'module': mod,
                                     'liborder': maksystel['deps']}}
            for obj, lib in homeres[ones]['list']:
                try:
                    obj_name = path.splitext(path.basename(
                        obj.replace('|', sep)))[0]
                    fic = whocallswho[lib][obj_name.upper()]
                except Exception as excpt:
                    raise Exception([filter_message(
                        {'name': 'compileTELEMAC::main:\n        '
                                 '+> missmatch between Fortran name '
                                 'and file name for: '
                                 + obj_name.upper()},
                        excpt, bypass)])
                if lib not in file_list:
                    file_list.update({lib: {'path': fic['path'],
                                            'files': []}})
                file_list[lib]['files'].append(fic['file'])
            if not path.exists(for_cmd) or rebuild == 2 or cleanup:
                put_scan_content(for_cmd, cfg['root'], file_list)
            else:
                fixe_list = get_scan_content(for_cmd, cfg['root'], bypass)
                # ~~> check the update for new libraries
                if file_list['general']['liborder'] != \
                        fixe_list['general']['liborder']:
                    fixe_list['general']['liborder'] = \
                        file_list['general']['liborder']
                    print(' ' * 9 + 'The number of elements linked '
                                    'together has changed: '
                          + ' | '
                          .join(file_list['general']['liborder']))
                    fixes = fixe_list.keys()
                    for lib in fixes:
                        if lib == 'general':
                            continue
                        if lib not in file_list:
                            del fixe_list[lib]
                    for lib in file_list:
                        if lib == 'general':
                            continue
                        if lib not in fixe_list:
                            fixe_list.update({lib: {
                                'path': file_list[lib]['path'],
                                'files': file_list[lib]['files']}})
                # ~~> add new files
                mes = ''
                for lib in file_list:
                    if lib == 'general':
                        continue
                    if lib in fixe_list:
                        for fic in file_list[lib]['files']:
                            if fic not in fixe_list[lib]['files']:
                                mes += '\n            ~ ' + lib + \
                                       ' | ' + fic
                                fixe_list[lib]['files'].append(fic)
                if mes != '':
                    print(' ' * 9 + 'The following have been added to'
                                    ' the CMDF file: ' + for_cmd + mes)
                # ~~> remove inexistant files
                mes = ''
                for lib in fixe_list:
                    if lib == 'general':
                        continue
                    fixes = fixe_list[lib]['files']
                    for fix in fixes:
                        if not path.exists(
                                path.join(fixe_list[lib]['path'],
                                          fix.replace('|', sep))):
                            mes += '\n            ~ ' + lib + \
                                   ' | ' + fix
                            index = fixe_list[lib]['files'].index(fix)
                            del fixe_list[lib]['files'][index]
                if mes != '':
                    print(' ' * 9 + 'The following will be removed '
                          'from the CMDF file: '
                          + for_cmd + mes)
                # ~~> put content as CMDF file
                put_scan_content(for_cmd, cfg['root'], fixe_list)


def compile_cmdf(bypass, ncsize, xcpts):
    """
    Compile files for each cmdf

    @param bypass (boolean) If true error are dismissed until the end
    @param ncsize (integer) Number of processor for parallel compilation
    """
    cfgname = CFGS.cfgname
    cfg = CFGS.configs[cfgname]
    cmdf_files = {}
    homeres = {}
    found = False
    rebuild = cfg['COMPILER']['REBUILD']
    for mod in cfg['COMPILER']['MODULES']:
        cmdf_files.update({mod: {}})
        if mod in cfg['MODULES']:
            found = found or (cfg['MODULES'][mod]['cmdfs'] != [])
            # make sure the key cmdfs exists
            for cmdf_file in cfg['MODULES'][mod]['cmdfs']:
                try:
                    cmdf = get_scan_content(
                        path.join(cfg['MODULES'][mod]['path'], cmdf_file),
                        cfg['root'], bypass)
                except Exception as excpt:
                    raise Exception([filter_message(
                        {'name': 'compileTELEMAC::main:\n      '
                                 ' +> Scanning the cmdf file: '
                                 + path.basename(cmdf_file)},
                        excpt, bypass)])
                cmdf_files[mod].update({cmdf['general']['name']: cmdf})
        # ~~ Look whether .o older than .f ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        for item in cmdf_files[mod]:
            print('\n\nCompiling from the tree top ' + item
                  + ' plus dependents\n' + '~' * 72 + '\n')
            maksystel = {'add': [], 'tag': [],
                         'deps': cmdf_files[mod][item]['general']['liborder'],
                         'lib': ''}
            homeres[item] = maksystel
            for lib in maksystel['deps']:
                for_dir = cmdf_files[mod][item][lib]['path']
                if mod in cfg['ADDONES']:
                    homeres[item]['lib'] = mod
                    for_dir = cmdf_files[mod][item][lib]['path']\
                        + sep + '.' + mod
                    create_directories(for_dir)
                for fli in cmdf_files[mod][item][lib]['files']:
                    # In case the file is in a subfolder of the module
                    # replace the | that defines the separator by the os
                    # separator
                    fle = fli.replace('|', sep)
                    # /!\ original file
                    src_name = cmdf_files[mod][item][lib]['path'] + sep + fle
                    obj_dir = for_dir.replace(path.join(cfg['root'], 'sources'),
                                              path.join(cfg['root'], 'builds',
                                                        cfgname, 'obj'))
                    create_directories(obj_dir)
                    obj_name = obj_dir + sep
                    obj_name += path.splitext(path.basename(fle))[0]
                    obj_name = obj_name + cfg['SYSTEM']['sfx_obj']
                    try:
                        if (is_newer(src_name, obj_name) == 1) \
                             and rebuild < 2:
                            homeres[item]['tag'].append((for_dir, fle, lib))
                        else:
                            if mod in cfg['ADDONES']:
                                shutil.copy(src_name, for_dir + sep + fle)
                            homeres[item]['add'].append((for_dir, fle, lib))
                    except Exception as excpt:
                        raise Exception([filter_message(
                            {'name':\
                                'compileTELEMAC::main:\n        '
                                '+> Could not find the following file '
                                'for compilation: '
                                + path.basename(src_name)
                                + '\n            ... so it may have to be '
                                'removed from the following cmdf file '},
                            excpt, bypass)])
            # ~~ Parallel log files
            tasks = []
            mes = Messages(size=10, ncsize=ncsize)
            # ~~ Creates modules and objects ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if not homeres[item]['add']:
                print('        +> There is no need to compile any object')
            else:
                # ~~ Refactor some of the names
                if mod in cfg['ADDONES']:
                    print('        +> Refactoring the tree top ' + item)
                    refactor_sources(homeres[item]['add'],
                                     cmdf_files[mod][item], False)
                print('        +> Compile / Assemble / Link')
                ibar = 0
                pbar = \
                    ProgressBar(maxval=len(homeres[item]['add'])).start()
                for pth, obj, lib in homeres[item]['add']:
                    # path is where the .o and .mod will eventually
                    # be created, for each file
                    out = create_obj_files(\
                            obj, item,
                            {'libname': lib,
                             'type': get_principal_wrap_names(\
                                        pth + sep + obj)[0],
                             'path': pth},
                            mes, tasks,
                            bypass, homeres)
                    for x, _, err, _, m in out:
                        if err == '':
                            pbar.write('    - completed: ' + m, ibar)
                        else:
                            xcpts.add_messages([
                                {'name': 'compileTELEMAC::create_obj_files'
                                         ':\n        +> failed: '
                                         + x.decode('utf-8') + '\n'
                                         + err}])
                        ibar = ibar + 1
                        pbar.update(ibar)
                    if xcpts.not_empty():
                        raise Exception(\
                            '\n\n Hummm ... I could not complete my work. '
                            '\n {}\n{}\n\n'.format('~' * 72,
                                                   xcpts.except_messages()))
                # ~~> waiting for the remaining queued jobs to complete
                out = mes.flush_cmd(tasks)
                for x, _, err, _, m in out:
                    if err == '':
                        pbar.write('    - completed: ' + m, ibar)
                    else:
                        xcpts.add_messages([
                            {'name': 'compileTELEMAC::create_obj_files:'
                                     '\n        +> failed: '
                                     + x.decode('utf-8') + '\n'
                                     + err}])
                    ibar = ibar + 1
                    pbar.update(ibar)
                pbar.finish()
                if xcpts.not_empty():
                    raise Exception(\
                      '\n\n Hummm ... I could not complete my work. '
                      '\n {}\n{}\n\n'.format('~' * 72, xcpts.except_messages()))
                sleep(1)
            if item == 'HOMERE_MASCARET':
                compile_mascaret_dependencies(rebuild, bypass, homeres, xcpts)
            # ~~ Creates libraries ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            found_lib = True
            for lib in homeres[item]['deps']:
                prog = item.lower()
                if 'homere_' in item.lower():
                    prog = prog.split('homere_')[1]
                f = create_lib_files(lib, mod, item, prog,
                                     mes, tasks, bypass, homeres)
                # ~~> waiting for the remaining queued jobs to complete
                out = mes.flush_cmd(tasks)
                for x, _, err, _, m in out:
                    if err == '':
                        print('    - completed: ' + m)
                    else:
                        xcpts.add_messages([
                            {'name':\
                             'compileTELEMAC::create_lib_files:'
                             '\n        +> failed: ' + x.decode('utf-8')
                             + '\n' + err}])
                if xcpts.not_empty():
                    raise Exception(\
                       '\n\n Hummm ... I could not complete my work. '
                       '\n {}\n{}\n\n'.format('~' * 72,
                                              xcpts.except_messages()))
                found_lib = found_lib and f
            if found_lib:
                print('        +> There is no need to package any library')
            else:
                sleep(1)
            # ~~ Creates executable ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if cfg['MODULES'][mod]['xexe'] != '':
                if mod not in cfg['ADDONES'].keys() and \
                        mod not in cfg['ODDONES'].keys():
                    found_exe = True
                    try:
                        prog = item.lower()
                        if 'homere_' in prog:
                            prog = prog.split('homere_')[1]
                        found_exe = create_exe_files(item, mod,
                                                     prog, mes,
                                                     bypass, homeres)
                    except Exception as excpt:
                        xcpts.add_messages([filter_message(
                            {'name': 'compileTELEMAC::main:'
                                     '\n        +> creating executable: '
                                     + item.lower()},
                            excpt, bypass)])
                    if found_exe:
                        print('        +> There is no need to create '
                              'the associate executable')
            # ~~ Creates a python module ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            if cfg['MODULES'][mod]['xpyd'] != '':
                found_pyd = True
                f = ''
                for obj, lib in homeres[item]['add']:
                    if lib == mod + '.' + item:
                        f = obj
                for obj, lib in homeres[item]['tag']:
                    if lib == mod + '.' + item:
                        f = obj
                if f == '':
                    xcpts.add_messages([
                        {'name': 'compileTELEMAC::create_pyd_files:'
                                 '\n        +> failed: ' + item
                                 + ' not found in adds or tags of'
                                 '\n                '
                                 + repr(homeres[item])}])
                try:
                    prog = item.lower()
                    if 'homere_' in prog:
                        prog = prog.split('homere_')[1]
                    found_pyd = create_pyd_files(item, f, mod,
                                                 prog, mes, bypass,
                                                 homeres)
                except Exception as excpt:
                    xcpts.add_messages([filter_message(
                        {'name': 'compileTELEMAC::main:'
                                 '\n        +> creating python module: '
                                 + item.lower()},
                        excpt, bypass)])
                if xcpts.not_empty():
                    raise Exception(\
                       '\n\n Hummm ... I could not complete my work. '
                       '\n {}\n{}\n\n'.format('~' * 72,
                                              xcpts.except_messages()))
                if found_pyd:
                    print('        +> There is no need to create '
                          'the associate python module')
    # ~~ End of scans for all cmdf files ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    if not found:
        xcpts.add_messages([
            {'name': 'compileTELEMAC::main:',
             'msg': 'Could not find any cmdf file for config '
                    + cfgname
                    + '. You may have to use the --rescan option'}])
