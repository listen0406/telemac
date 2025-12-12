#!/usr/bin/env python3
"""
build_telemac.py - simple CMake wrapper for TELEMAC

Environment variables (all optional):
  - HOMETEL: project root directory (contains the root CMakeLists.txt)
  - BUILD_DIR: absolute path to the build directory
  - BUILD_TYPE: CMake build type (Release/Debug/RelWithDebInfo/MinSizeRel)
                Default: Release
  - <DEP>_ROOT: root directory of optional dependencies (MED, MPI, METIS,
                MUMPS, AED2, GOTM)

Examples
--------
  $ export HOMETEL=$HOME/telemac
  $ export BUILD_TYPE=Release
  $ export PATH=$HOMETEL/scripts/python3:$PATH
  $ build_telemac.py --deps mpi mumps med -m telemac2d telemac3d -j 8
  $ build_telemac.py --rebuild                                  # clean + full build
  $ build_telemac.py --clean                                    # remove the build dir
  $ build_telemac.py --check                                    # run check_code()
  $ build_telemac.py --fc gfortran                              # choose Fortran compiler
  $ build_telemac.py -b Debug -d $HOMETEL/builds/main-gnu-debug # debug + new build dir
  $ build_telemac.py --install $HOME/telemac                    # install to $HOME/telemac
"""
import argparse
import logging
import os
import shlex
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Dict, List, Optional

from build.check_code import check_code

ALLOWED_MODULES: List[str] = [
    "api",
    "artemis",
    "gaia",
    "khione",
    "mascaret",
    "nestor",
    "postel3d",
    "stbtel",
    "telemac2d",
    "telemac3d",
    "tomawac",
    "ad",
    "bief",
    "damocles",
    "gretel",
    "hermes",
    "identify_liq_bnd",
    "parallel",
    "partel",
    "special",
    "waqtel",
    "telapy",
    "hermes_wrapping",
    "all",
]

ALLOWED_DEPS: List[str] = [
    "med",
    "mpi",
    "mumps",
    "aed2",
    "gotm",
    "metis",
    "all",
]

DEP_TO_CMAKE_OPTION: Dict[str, str] = {
    "med": "USE_MED",
    "mpi": "USE_MPI",
    "mumps": "USE_MUMPS",
    "aed2": "USE_AED2",
    "gotm": "USE_GOTM",
    # "metis" is handled implicitly with MPI in the project's CMake
}


def gather_roots_from_env() -> Dict[str, str]:
    """Collect allowed *_ROOT variables from the environment.

    We pick up (if present): MED_ROOT, MPI_ROOT, METIS_ROOT, MUMPS_ROOT,
    AED2_ROOT, GOTM_ROOT. Other *_ROOT variables are ignored.
    """
    roots = {}
    for k, v in os.environ.items():
        if k.endswith("_ROOT") and v:
            prefix = k[:-5].lower()
            if prefix in ALLOWED_DEPS[:-1]:
                roots[k] = v
    return roots


def cmake_bool(val: bool) -> str:
    return "ON" if val else "OFF"


def shlex_join(cmd: List[str]) -> str:
    """Return a shell-escaped command line for logging."""
    try:
        from shlex import join as _join  # type: ignore[attr-defined]

        return _join(cmd)
    except Exception:
        return " ".join(shlex.quote(c) for c in cmd)


def choose_generator(fc: Optional[str]) -> str:
    """Select an appropriate Makefiles generator by platform.

    - POSIX (Linux/macOS): "Unix Makefiles"
    - Windows: "MinGW Makefiles"
    """
    if sys.platform.startswith("win"):
        return "MinGW Makefiles"
    return "Unix Makefiles"


# ANSI colours for interactive terminals
if sys.stdout.isatty():
    GREEN = "\u001b[92m"
    RED = "\u001b[91m"
    RESET = "\u001b[0m"
else:
    GREEN = ""
    RED = ""
    RESET = ""


def run(cmd: List[str], cwd: Path = None) -> int:
    # Compact one-line echo of the command (no leading blank line)
    print(">>>", shlex_join(cmd))
    try:
        proc = subprocess.run(cmd, cwd=str(cwd) if cwd else None, check=False)
        return proc.returncode
    except FileNotFoundError as e:
        logging.error(f"Executable not found: {e}")
        return 127


def parse_args(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        prog="build_telemac.py",
        description=(
            "Configure and build TELEMAC with CMake.\n\n"
            "Environment variables (all optional):\n"
            "  - HOMETEL: project root directory\n"
            "  - BUILD_DIR : path to the build directory (usually under $HOMETEL/builds)\n"
            "  - BUILD_TYPE: CMake build type (Release/Debug/RelWithDebInfo/MinSizeRel)\n"
            "  - <DEP>_ROOT: roots of optional dependencies\n"
            "\n"
            "Examples:\n"
            "  $ export HOMETEL=$HOME/telemac\n"
            "  $ export BUILD_TYPE=Release\n"
            "  $ export PATH=$HOMETEL/scripts/python3:$PATH\n"
            "  $ build_telemac.py --deps mpi mumps med -m telemac2d telemac3d -j 8\n"
            "  $ build_telemac.py --rebuild\n"
            "  $ build_telemac.py --clean\n"
            "  $ build_telemac.py --check\n"
            "  $ build_telemac.py --fc gfortran\n"
            "  $ build_telemac.py -b Debug -d $HOMETEL/builds/main-gnu-debug\n"
            "  $ build_telemac.py --install $HOME/telemac\n"
        ),
        formatter_class=lambda prog: argparse.RawDescriptionHelpFormatter(
            prog, max_help_position=30, width=80
        ),
    )

    parser.add_argument(
        "--rootdir",
        "-r",
        default=None,
        help="Path to the TELEMAC project root (overrides $HOMETEL).",
    )

    parser.add_argument(
        "--builddir",
        "-d",
        default=None,
        help="Path to the build directory (overrides $BUILD_DIR).",
    )

    parser.add_argument(
        "--deps",
        nargs="+",
        default=["all"],
        metavar="DEPENDENCY",
        help=(
            "Dependencies to enable. Allowed dependencies: "
            f"{', '.join(ALLOWED_DEPS)}. "
            "'all' (default) enables everything. "
            "'metis' is implicit with 'mpi'."
        ),
    )

    parser.add_argument(
        "--modules",
        "-m",
        nargs="+",
        default=["all"],
        metavar="MODULE",
        help=(
            "CMake targets to build. 'all' (default) builds everything.\n"
            f"Allowed modules: {', '.join(ALLOWED_MODULES)}."
        ),
    )

    parser.add_argument(
        "-j",
        type=int,
        default=os.cpu_count() or 1,
        help="Number of parallel jobs/cores. Default: number of CPU cores.",
    )

    parser.add_argument(
        "--build-type",
        "-b",
        default=None,
        help=(
            "CMake build type (Release/Debug/RelWithDebInfo/MinSizeRel). "
            "Overrides $BUILD_TYPE environment variable if defined. "
            "Default: Release"
        ),
    )

    # No user-facing generator option (we choose based on platform/compiler)

    parser.add_argument(
        "--cmake", default="cmake", help="Path to the CMake executable."
    )

    parser.add_argument(
        "--clean",
        action="store_true",
        help="Delete the entire build directory and exit.",
    )

    parser.add_argument(
        "--rebuild",
        action="store_true",
        help="Start from scratch (equivalent to --clean then build).",
    )

    parser.add_argument(
        "--check",
        action="store_true",
        help=(
            "Check that the Fortran sources follow TELEMAC coding conventions "
            "and display a report."
        ),
    )

    parser.add_argument(
        "--fc",
        default=None,
        help=(
            "Fortran compiler to use (name or absolute path). If provided, "
            "it's passed as -DCMAKE_Fortran_COMPILER=<value>. Otherwise, "
            "CMake chooses the default (usually gfortran on Linux)."
        ),
    )

    parser.add_argument(
        "--install",
        default=None,
        metavar="INSTALL_DIR",
        help=("Install TELEMAC to the specified directory."),
    )

    return parser.parse_args(argv)


def main(argv: List[str]) -> int:
    logging.basicConfig(
        level=logging.INFO, format="[%(levelname)s] %(message)s"
    )

    args = parse_args(argv)

    # Precedence: CLI > env var
    root_dir = args.rootdir or os.environ.get("HOMETEL")
    build_dir = args.builddir or os.environ.get("BUILD_DIR")
    build_type = args.build_type or os.environ.get("BUILD_TYPE") or "Release"

    if not root_dir:
        # Guess root_dir from the script path
        script_dir = os.path.dirname(os.path.realpath(__file__))
        root_dir = os.path.dirname(os.path.dirname(script_dir))

    source_dir = Path(root_dir).resolve()

    # Check mode only
    if args.check:
        check_code(root_dir)
        return 0

    # Check Fortran compiler name (if provided)
    fc_name = ""
    if args.fc:
        fc_name = Path(args.fc).name.lower()
    elif "FC" in os.environ:
        fc_name = os.environ["FC"]

    # Resolve build_dir
    if not build_dir:
        compiler = fc_name if fc_name != "" else "gfortran"
        config = build_type.lower()
        result = subprocess.run(
            ["git", "-C", root_dir, "rev-parse", "--abbrev-ref", "HEAD"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            check=True,
        )
        branch = result.stdout.strip()
        if branch:
            build_dir = os.path.join(
                root_dir, "builds", f"{branch}_{compiler}_{config}"
            )
        else:
            build_dir = os.path.join(root_dir, "builds", f"{compiler}_{config}")

    build_dir = Path(build_dir).resolve()

    # Install mode: skip build if only installing
    if args.install:
        install_dir = Path(args.install).resolve()

        # Check if build directory exists
        if not build_dir.exists():
            logging.error(
                f"Build directory does not exist: {build_dir}\n"
                "Please build the project first before installing."
            )
            print(f"\n{RED}My work crashed{RESET}\n")
            return 1

        # Perform installation
        logging.info(f"Installing from: {build_dir}")
        logging.info(f"Installing to: {install_dir}")

        install_cmd = [
            args.cmake,
            "--install",
            str(build_dir),
            "--prefix",
            str(install_dir),
        ]

        rc = run(install_cmd)
        if rc == 0:
            print(f"\n{GREEN}Installation complete{RESET}\n")
        else:
            print(f"\n{RED}Installation failed{RESET}\n")
        return rc

    # Cleaning
    if args.clean or args.rebuild:
        if build_dir.exists():
            logging.info(f"Removing build directory: {build_dir}")
            shutil.rmtree(build_dir)
        else:
            logging.info(
                f"Nothing to clean, folder does not exist: {build_dir}"
            )
        if args.clean and not args.rebuild:
            return 0

    # Prepare build directory
    build_dir.mkdir(parents=True, exist_ok=True)

    # Dependencies
    requested_deps = set(args.deps)
    if "all" in requested_deps:
        requested_deps = {"med", "mpi", "mumps", "aed2", "gotm"}
    if "mumps" in requested_deps:
        requested_deps.add("mpi")  # consistency with CMake

    # Remove aed2 if nagfor is the compiler
    if fc_name == "nagfor" and "aed2" in requested_deps:
        requested_deps.remove("aed2")

    generator = choose_generator(args.fc)

    cmake_args: List[str] = [
        args.cmake,
        "-S",
        str(source_dir),
        "-B",
        str(build_dir),
        f"-DCMAKE_BUILD_TYPE={build_type}",
        "-G",
        generator,
    ]
    if args.fc:
        cmake_args.append(f"-DCMAKE_Fortran_COMPILER={args.fc}")

    # Toggle USE_* options
    for dep, cm_opt in DEP_TO_CMAKE_OPTION.items():
        cmake_args.append(
            f"-D{cm_opt}:BOOL={cmake_bool(dep in requested_deps)}"
        )

    # Enable TelApy / Hermes wrapping when requested
    modules = args.modules
    want_telapy = (
        "all" in modules or "telapy" in modules
    ) and fc_name != "nagfor"
    want_hermes_wrap = ("all" in modules) or ("hermes_wrapping" in modules)
    if want_telapy:
        cmake_args.append("-DBUILD_TELAPY:BOOL=ON")
    if want_hermes_wrap:
        cmake_args.append("-DBUILD_HERMES_WRAPPING:BOOL=ON")

    # Forward *_ROOT variables
    roots = gather_roots_from_env()
    if roots:
        for k, v in roots.items():
            cmake_args.append(f"-D{k}={v}")

    logging.info(f"Root directory = {source_dir}")
    logging.info(f"Build directory  = {build_dir}")
    logging.info(f"Build type: {build_type}")
    logging.info(f"Enabled dependencies: {sorted(requested_deps)}")
    logging.info(f"CMake generator: {generator}")
    if args.fc:
        logging.info(f"Fortran compiler: {args.fc}")
    if want_telapy or want_hermes_wrap:
        logging.info(
            f"Python extensions: TelApy={want_telapy}, HermesWrapping={want_hermes_wrap}"
        )

    # Configure
    rc = run(cmake_args)
    if rc != 0:
        print(f"\n{RED}My work crashed{RESET}\n")
        return rc

    # Build
    build_cmd: List[str] = [args.cmake, "--build", str(build_dir)]
    build_cmd += ["--parallel", str(args.j)]

    # Targets
    if "all" not in modules:
        invalid = [m for m in modules if m not in ALLOWED_MODULES]
        if invalid:
            logging.error(
                f"Unknown modules: {invalid}. Allowed modules: {sorted(ALLOWED_MODULES)}"
            )
            print(f"\n{RED}My work crashed{RESET}\n")
            return 2
        for m in modules:
            if m == "telapy":
                build_cmd += ["--target", "_api"]
            elif m == "hermes_wrapping":
                build_cmd += ["--target", "_hermes"]
            else:
                build_cmd += ["--target", m]

    rc = run(build_cmd)
    if rc == 0:
        print(f"\n{GREEN}My work is done{RESET}\n")
    else:
        print(f"\n{RED}My work crashed{RESET}\n")
    return rc


if __name__ == "__main__":
    # Avoid Jupyter/Notebook extra argv when executed in such environments
    argv = [a for a in sys.argv[1:] if a != "-f"]
    sys.exit(main(argv))
