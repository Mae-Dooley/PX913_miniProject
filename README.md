# PX913_miniProject

This repository is for the mini project on electrostatics.

In order to run this program simply run the shell script 'build_script'.
The script will compile all the files together, run the fortran program 'main_program' and then run the python code to plot the data.
If there is an error in either compilation or execution of the fortran then the script will not attempt to run the python.
Note: The python script will only run in an environment that contains the following libraries:
numpy, xarray, matplotlib, tex, netcdf.
you also must have netCDF for fortran but the build script should find this on your system.
