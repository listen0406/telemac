"""
Script for validation of the api
"""

import os
import shutil
import time
from filecmp import cmp

from execution.telemac_cas import TelemacCas, get_dico
from utils.exceptions import TelemacException


def pre_api(my_vnv_study):
    """
    Duplicate study for api run

    @param my_vnv_study (vnv_study) The study in which to add api runs
    """

    _, old_time = my_vnv_study.action_time["pre"]
    my_vnv_study.action_time["pre"] = [False, 0.0]
    start_time = time.time()

    for name, study in my_vnv_study.studies.items():
        api_name = name + "_api"

        # We need to copy all the files from study into the new study
        # Build directory for api study
        api_vnv_working_dir = my_vnv_study.build_vnv_working_dir(api_name)

        # No api for those modules
        if study.code_name in ["stbtel", "postel3d"]:
            print(
                "  ~> Not doing api run for this module {}".format(
                    study.code_name
                )
            )

        # Temporary study just to copy the files
        study.copy_files(
            api_vnv_working_dir,
            verbose=my_vnv_study.options.verbose,
            copy_cas_file=True,
        )

        cmd = "cd {wdir} && mpirun -n {ncsize} template.py {module} {cas} --double-run".format(
            wdir=api_vnv_working_dir,
            ncsize=max(1, study.ncsize),
            module=study.code_name,
            cas=os.path.basename(study.steering_file),
        )

        # Handle in coupling cases when the coupled steering file is using the
        # same file as the main one
        # This does not work with the api as we do not have a temporary folder
        if study.code_name != "mascaret":
            cas = study.cas
            in_files = [cas.get(key) for key in cas.in_files]

            pwd = os.getcwd()

            os.chdir(api_vnv_working_dir)

            modified = False
            for mod, tmp_cpl_cas in study.cpl_cases.items():
                # Looking for input file that is in both the main steering and the
                # coupled one
                cpl_cas = TelemacCas(
                    os.path.basename(tmp_cpl_cas.file_name), get_dico(mod)
                )
                for key in cpl_cas.in_files:
                    ffile = cpl_cas.get(key)
                    if ffile in in_files:
                        root, ext = os.path.splitext(ffile)
                        new_file = root + "_" + mod + ext
                        print(" ~> Copying {} -> {}".format(ffile, new_file))
                        # Copying file
                        shutil.copy2(
                            os.path.join(api_vnv_working_dir, ffile),
                            os.path.join(api_vnv_working_dir, new_file),
                        )
                        print(" ~> Modifying in {}: {}".format(mod, key))
                        # Changing value in steering file
                        cpl_cas.set(key, new_file)

                        modified = True
                # If we made some modification overwriting the steering case
                if modified:
                    cpl_cas.write(
                        os.path.join(api_vnv_working_dir, cpl_cas.file_name)
                    )
                del cpl_cas

            os.abortchdir(pwd)

        my_vnv_study.add_command(api_name, cmd, hpc=True)

    end_time = time.time()
    # Updating action_time information
    my_vnv_study.action_time["pre"] = [True, old_time + end_time - start_time]


def check_api(my_vnv_study):
    """
    Compare output files between normal run and api run

    @param my_vnv_study (vnv_study) The study for which to do the check
    """

    _, old_time = my_vnv_study.action_time["vnv"]
    my_vnv_study.action_time["vnv"] = [False, 0.0]
    start_time = time.time()

    for name, study in my_vnv_study.studies.items():

        # No api for those modules
        if study.code_name in ["stbtel", "postel3d"]:
            print(
                "  ~> Not doing api run for this module {}".format(
                    study.code_name
                )
            )

        api_name = name + "_api"

        api_vnv_working_dir = my_vnv_study.build_vnv_working_dir(api_name)
        vnv_working_dir = my_vnv_study.build_vnv_working_dir(name)

        # Building list of cas for which to check output files
        out_files = []
        if study.code_name == "mascaret":
            for ffile, ftype in study.cas.out_files.items():
                if ftype == "listing":
                    continue
                out_files.append(ffile)

        else:
            cases = [study.cas]

            for cas in study.cpl_cases.values():
                cases.append(cas)

            for cas in cases:
                for key in cas.out_files:
                    out_files.append(cas.get(key))

        for out_file in out_files:

            print(
                " " * 8
                + "+> checking files for {} vs {}".format(name, api_name)
            )
            ffile = os.path.join(vnv_working_dir, out_file)
            api_ffile = os.path.join(api_vnv_working_dir, out_file)
            compare = cmp(ffile, api_ffile)

            if not compare:
                raise TelemacException(
                    "Difference in {} ({} vs {})".format(
                        out_file, name, api_name
                    )
                )

    end_time = time.time()
    # Updating action_time information
    my_vnv_study.action_time["vnv"] = [True, old_time + end_time - start_time]


def copy_files(module, cas_file, dest, cpl_mod=None, cpl_cas=None):
    """
    Copy input files into validation folder if HOMETEL and USETEL other wise
    running in cas folder

    @param module (str) Name of the TELEMAC module
    @param cas_file (str) Steering file
    @param dest (str) Destiniation folder (created if it does not exist)
    @param cpl_mod (str) Name of the coupled module
    @param cpl_cas (str) Steering file of the coupled module
    @return The working directory in which the files have been copied
    """
    from mpi4py import MPI

    if "USETELCFG" in os.environ and "HOMETEL" in os.environ:
        vnv_working_dir = os.path.join(
            os.getcwd(),
            "vnv_api",
            dest,
            os.environ["USETELCFG"],
        )

        # Create folders if they do not exist
        if MPI.COMM_WORLD.Get_rank() == 0:
            if not os.path.exists(vnv_working_dir):
                print("  ~> Creating: ", vnv_working_dir)
                os.makedirs(vnv_working_dir)
            os.chdir(os.path.dirname(cas_file))
            dico_file = get_dico(module)
            cas = TelemacCas(cas_file, dico_file)

            cas.copy_cas_files(vnv_working_dir, copy_cas_file=True)

            del cas

            if cpl_cas is not None:
                os.chdir(os.path.dirname(cpl_cas))
                dico_file = get_dico(cpl_mod)
                cas = TelemacCas(cpl_cas, dico_file)

                cas.copy_cas_files(vnv_working_dir, copy_cas_file=True)
                del cas
        MPI.COMM_WORLD.barrier()

    else:
        vnv_working_dir = os.path.dirname(cas_file)

    return vnv_working_dir
