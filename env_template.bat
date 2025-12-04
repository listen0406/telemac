@echo off
rem Example of a TELEMAC environment setup for Windows
rem Sourcing it will position some environment variables that may be hepful to
rem build and run TELEMAC.

rem Path to TELEMAC root directory
set HOMETEL=%~dp0

rem Add TELEMAC Python scripts to PATH and PYTHONPATH
set PATH=%HOMETEL%\scripts\python3;%PATH%
set PYTHONPATH=%HOMETEL%\scripts\python3

rem Force Python to flush its output
set PYTHONUNBUFFERED=1

rem Optional user-installed dependencies
set MED_ROOT=%USERPROFILE%\telemac-deps\med-4.1.0
set AED2_ROOT=%USERPROFILE%\telemac-deps\libaed2-1.1.0
set GOTM_ROOT=%USERPROFILE%\telemac-deps\gotm-5.3.0

rem Add optional dependencies to PATH
set PATH=%MED_ROOT%\lib;%AED2_ROOT%\lib;%GOTM_ROOT%\lib;%PATH%