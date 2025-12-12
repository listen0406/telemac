# Building TELEMAC

The TELEMAC system is written in Fortran 90 and uses a subset of the features
provided by the Fortran 2003 standard. As a result, any recent Fortran compiler
should be able to compile the different modules of the system.

Additionnaly, TELEMAC building, execution and validation depend on a set of
Python scripts.

> **Requirements**
>
> * **CMake ≥ 3.18**
> * **Python ≥ 3.8**
> * A Fortran toolchain (e.g. GNU gfortran, Intel ifort/ifx, or MinGW gfortran on Windows)
>
> **Generators**: for now, **only Makefile-based generators** are supported, as
> this is required for User Fortran support.

A more thorough list of TELEMAC prerequisites and dependencies can be found
[here](REQUIREMENTS.md), including both mandatory and optional ones.

Furthermore, specific instructions for building the TELEMAC system with all its
required and optional dependencies are available for Windows and Linux:

* **Windows** users can look at the
[wintel](https://gitlab.pam-retd.fr/otm/wintel) Git Repository, which provides
all the necessary information to build TELEMAC on Windows using MinGW-w64.

* **Linux** users can find information on how to build TELEMAC on their
distribution on the
[TELEMAC Wiki](http://wiki.opentelemac.org/doku.php?id=installation_notes_2_beta).

---

## 0) Get the sources

```bash
$ git clone https://gitlab.pam-retd.fr/otm/telemac-mascaret.git telemac
$ cd telemac
```

> Git LFS is mandatory to retrieve binary files such as SELAFIN and MED meshes.

---

## 1) Environment setup

There are two ways to build the TELEMAC system modules. The first, and easiest,
is to use the provided `build_telemac.py` script, which calls CMake and a
Fortran compiler, and builds the system according to the selected options. If
you plan to do this, the only mandatory requirement is that your `PATH`
environment variable includes the TELEMAC `scripts/python3` subdirectory before
running the script.

The second way involves calling CMake directly and does not require setting any
environment variable.

However, in both cases, you may want to set a few environment variables before
configuring the build. You may do this ad-hoc in your shell, or create a small
helper script.

### 1.1 Linux / macOS (Bash)

Create a file named, for example, `setenv_telemac.sh` and source it:

```bash
#!/usr/bin/env bash
# Adjust these paths to your machine
export HOMETEL="/path/to/your/local/telemac"
export BUILD_TYPE=Release

# You can also specify a specific build directory
export BUILD_DIR="$HOMETEL/builds/my_custom_build"

# Runtime paths (shared libraries and project Python scripts)
export PATH="$HOMETEL/scripts/python3:${PATH}"

# Optional dependencies (set the ones you actually use)
#   MED, MPI, METIS, MUMPS, AED2, GOTM …
# For each dependency that is NOT installed system-wide:
#   1) define <DEP>_ROOT to its installation prefix
#   2) add <DEP>_ROOT/lib to LD_LIBRARY_PATH
# Example (uncomment and adapt as needed):
# export MPI_ROOT=/opt/mpich-4.0.2
# export MED_ROOT=/opt/med-4.1.1
# export MUMPS_ROOT=/opt/mumps-5.6.6.2
# export AED2_ROOT=/opt/aed2-1.1.0
# export GOTM_ROOT=/opt/gotm-5.3.0
# export METIS_ROOT=/opt/metis-5.1.0
# export LD_LIBRARY_PATH="$MPI_ROOT/lib:$MED_ROOT/lib:$MUMPS_ROOT/lib:$AED2_ROOT/lib:$GOTM_ROOT/lib:$METIS_ROOT/lib:$LD_LIBRARY_PATH"
```

Then:

```bash
$ source ./setenv_telemac.sh
```

### 1.2 Windows (Batch)

Create a file named, for example, `setenv_telemac.bat` and run it in the same
terminal before building:

```bat
@echo off
rem Adjust these paths to your machine
set HOMETEL=C:\path\to\your\local\telemac
set BUILD_TYPE=Release

rem Project Python scripts on PATH
set PATH=%HOMETEL%\scripts\python3;%PATH%

rem Optional dependencies (set the ones you actually use)
rem   MED, MPI, METIS, MUMPS, AED2, GOTM …
rem For each dependency that is NOT installed system-wide, define <DEP>_ROOT:
rem set MPI_ROOT=C:\libs\mpich-4.0.2
rem set MED_ROOT=C:\libs\mmed-4.1.1
rem set MUMPS_ROOT=C:\libs\mumps-5.6.6.2
rem set AED2_ROOT=C:\libs\aed2-1.1.0
rem set GOTM_ROOT=C:\libs\gotm-5.3.0
rem set METIS_ROOT=C:\libs\mmetis-5.1.0
```

> **Tip (Windows):**
> Ensure `mingw32-make.exe` and `gfortran.exe` are on your `PATH`.

---

## 2) Building with the helper script (`build_telemac.py`)

The easiest way to build is to use the provided Python wrapper, which
configures CMake and then builds the requested targets.

> **Note:**  
> Setting `HOMETEL` and `BUILD_DIR` is optional. You may also pass the TELEMAC 
> root and build directories directly to `build_telemac.py`, or let the script 
> infer them based on its location, compiler, current Git branch (if any), and 
> CMake build type.

### 2.1 Basic usage

```bash
$ build_telemac.py -j 8
```

By default this will:

* use **Makefile** generators only (auto-selected per platform):
  * Linux/macOS → `Unix Makefiles`
  * Windows → `MinGW Makefiles`
* configure in **Release** mode (change with `--build-type` or with `BUILD_TYPE`),
* build **all modules** with **all standard optional dependencies** enabled
  (MED, MPI, MUMPS, AED2, GOTM). METIS is implicitly used when MPI is enabled.

### 2.2 Common options

* `--rootdir <path>` / `-r <path>` — path to the TELEMAC root directory
  Overrides `HOMETEL` if the latter is set.

* `--builddir <path>` / `-d <path>` — path to the build directory.
  Overrides `BUILD_DIR` if the latter is set.

* `--deps` — dependencies to enable (space-separated list): `all` (default) |
  `med` | `mpi` | `mumps` | `aed2` | `gotm` | `metis`

* `-m / --modules` — modules (CMake targets) to build. Available values:

  ```
  api  artemis  gaia  khione  mascaret  nestor  postel3d  stbtel
  telemac2d  telemac3d  tomawac  ad  bief  damocles  gretel  hermes
  identify_liq_bnd  parallel  partel  special  waqtel  telapy  hermes_wrapping
  all
  ```

  * `all` (default) builds everything.
  * When building **only** `telapy` or `hermes_wrapping` (i.e. without `all`):
    the script maps them to the CMake targets **`_api`** and **`_hermes`**
    respectively, and enables the corresponding build options.

* `--build-type <type>` / `-b <type>` — CMake build type (`Release`/`Debug`/`RelWithDebInfo`/`MinSizeRel`).
  Overrides `BUILD_TYPE` if the latter is set.

* `-j <N>` — number of parallel jobs.
* `--fc <compiler>` — choose the Fortran compiler (name or absolute path).
  If omitted, CMake chooses the system default (often `gfortran`).
* `--clean` — delete the entire build directory and exit.
* `--rebuild` — clean then configure & build again.
* `--check` — run `compilation.check_code.check_code()` *without* building.
* `--install <path>` — install TELEMAC in the given directory. Does not
  perform the build, so TELEMAC must already have been built.

### 2.3 Examples

**Linux, full build (Release) with Makefiles and 12 jobs**
```bash
$ cd $HOME/telemac
$ export PATH=$PWD/scripts/python3:$PATH
$ build_telemac.py -j 12
```

**Windows + MinGW gfortran, specific modules**
```bat
> cd %USERPROFILE%\telemac
> set PATH=%CD%\scripts\python3;%PATH%
> build_telemac.py -m telemac2d telemac3d --deps mpi med -j 8
```

**Linux, TelApy only (maps to target `_api`)**
```bash
$ cd $HOME/telemac
$ export PATH=$PWD/scripts/python3:$PATH
$ build_telemac.py -m telapy
```

**Linux, install in a specific directory**
```bash
$ cd $HOME/telemac
$ export PATH=$PWD/scripts/python3:$PATH
$ build_telemac.py -j 12
$ build_telemac.py --install $HOME/.local/telemac
```

When the build completes successfully, the script prints:

```
My work is done
```

On failure it prints:

```
My work crashed
```

---

## 3) Building directly with CMake (advanced)

This section shows the equivalent CMake commands if you prefer not to use the
helper script.

### 3.1 Generator selection (Makefiles only)

Choose a Makefile-based generator that matches your platform:

* Linux/macOS → `-G "Unix Makefiles"`
* Windows → `-G "MinGW Makefiles"`

### 3.2 Configure step

Start from a clean (or empty) build directory, referenced by `BUILD_DIR`.

**Linux/macOS (Unix Makefiles)**
```bash
cmake -S "$HOMETEL" -B "$BUILD_DIR" -G "Unix Makefiles" \
  -DCMAKE_BUILD_TYPE=Release \
  -DUSE_MPI=ON -DUSE_MED=ON -DUSE_MUMPS=ON -DUSE_AED2=OFF -DUSE_GOTM=OFF \
  -DBUILD_TELAPY=ON -DBUILD_HERMES_WRAPPING=OFF
```

**Windows (MinGW Makefiles)**
```bat
cmake -S "%HOMETEL%" -B "%BUILD_DIR%" -G "MinGW Makefiles" ^
  -DCMAKE_BUILD_TYPE=Release ^
  -DUSE_MPI=OFF -DUSE_MED=ON -DUSE_MUMPS=OFF -DUSE_AED2=OFF -DUSE_GOTM=OFF
```

**Selecting a Fortran compiler**

If you need to override the default compiler:

```bash
# Linux/macOS
cmake -S "$HOMETEL" -B "$BUILD_DIR" -G "Unix Makefiles" \
  -DCMAKE_Fortran_COMPILER=gfortran

# Windows (examples)
cmake -S "%HOMETEL%" -B "%BUILD_DIR%" -G "NMake Makefiles" -DCMAKE_Fortran_COMPILER=ifort
cmake -S "%HOMETEL%" -B "%BUILD_DIR%" -G "MinGW Makefiles" -DCMAKE_Fortran_COMPILER=gfortran
```

**Passing dependency roots**

CMake will pick up your `*_ROOT` variables when they are also forwarded as cache
entries; you can pass them explicitly if needed:

```bash
cmake -S "$HOMETEL" -B "$BUILD_DIR" -G "Unix Makefiles" \
  -DUSE_MPI=ON -DMPI_ROOT="$MPI_ROOT" \
  -DUSE_MED=ON -DMED_ROOT="$MED_ROOT" \
  -DUSE_MUMPS=ON -DMUMPS_ROOT="$MUMPS_ROOT" \
  -DUSE_AED2=ON -DAED2_ROOT="$AED2_ROOT" \
  -DUSE_GOTM=ON -DGOTM_ROOT="$GOTM_ROOT"
```

### 3.3 Build step

Build everything:

```bash
cmake --build "$BUILD_DIR" --parallel 8
```

Build specific modules (targets):

```bash
# Standard modules
cmake --build "$BUILD_DIR" --target telemac2d --parallel 8

# TelApy and Hermes wrapping: individual targets are named _api and _hermes
cmake --build "$BUILD_DIR" --target _api --parallel 8
cmake --build "$BUILD_DIR" --target _hermes --parallel 8
```

### 3.4 Runtime environment

The runtime environment must match the build environment.

**Tip** After a successful build, you can verify everything works by 
navigating to `examples/telemac2d/goutteo` and running:  
`telemac2d.py t2d_gouttedo.cas`

### 3.5 Installation step

After building, you can install TELEMAC in a specific directory:

```bash
cmake --install "$BUILD_DIR" --prefix $HOME/telemac
```

On Linux, installing in system directories (e.g., `/opt`) typically requires
root privileges:

```bash
sudo cmake --install "$BUILD_DIR" --prefix /opt/telemac
```

---

## 4) Troubleshooting

* **CMake cannot find a dependency** — ensure you have set `<DEP>_ROOT` and, on
  Linux/macOS, that `<DEP>_ROOT/lib` is visible through `LD_LIBRARY_PATH`.
* **Choosing a specific Fortran compiler** — pass `--fc <compiler>` to the
  helper script or `-DCMAKE_Fortran_COMPILER=<compiler>` directly to CMake.

---

## 5) Summary

1) Install **CMake ≥ 3.18** and **Python ≥ 3.8**.
2) Clone the repository.
3) Add the TELEMAC Python scripts directory to `PATH`.
4) Either run `build_telemac.py` or drive CMake manually with a
   **Makefile-based generator**.
