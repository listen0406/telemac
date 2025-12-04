@echo off
set PROMPT=(telemac main) %PROMPT%
rem Path to TELEMAC root directory
for %%a in ("%~dp0.") do set HOMETEL=%%~dpa
set HOMETEL=C:\telemac\
echo %HOMETEL%
rem Path to dependencies
set EXTERNAL=C:\telemac\external
rem Path to this file
set SOURCEFILE=%~dp0%~nx0
rem Configuration file
set SYSTELCFG=%~dp0systel.cfg
rem Name of the configuration to use
set USETELCFG=gnu.static

rem Add Python to PATH and unset PYTHONHOME
set PATH=%EXTERNAL%\python-3.11.9\Scripts;%EXTERNAL%\python-3.11.9;%PATH%
set PYTHONHOME=

rem Add Mingw to PATH
set PATH=C:\opentelemac-mascaret\mingw64_85\bin;%PATH%

rem Add TELEMAC binaries directory to PATH
set PATH=%HOMETEL%\builds\%USETELCFG%\lib;%PATH%
rem Add TELEMAC Python scripts folder to PATH
set PATH=%HOMETEL%\scripts\python3;%PATH%

rem Paths to external libraries
rem HDF5
set HDF5HOME=%EXTERNAL%\hdf5-1.10.9
set PATH=%HDF5HOME%\bin;%PATH%
rem MED
set MEDHOME=%EXTERNAL%\med-4.1.1
set PATH=%MEDHOME%\bin;%PATH%
rem METIS
set METISHOME=%EXTERNAL%\metis-5.1.0
set PATH=%METISHOME%\bin;%PATH%
rem MSPMPI
set MPIHOME=%EXTERNAL%\msmpi-10.1.3
set PATH=%MPIHOME%\bin;%PATH%
rem OPENBLAS, SCALAPACK and MUMPS
set OPENBLASHOME=%EXTERNAL%\openblas-0.3.25
set SCALAPACKHOME=%EXTERNAL%\scalapack-2.1.0
set MUMPSHOME=%EXTERNAL%\mumps-5.6.2
rem AED
set AEDHOME=%EXTERNAL%\libaed2-1.2.0
rem GOTM
set GOTMHOME=%EXTERNAL%\gotm-2019-06-14-opentelemac
set PATH=%GOTMHOME%\bin;%PATH%
