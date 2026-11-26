! Author:
! Date created:
! Last edited:
! Description: Main program to assemble to modules and execute the flow
PROGRAM main

    USE, intrinsic :: iso_fortran_env
    USE initialiser
    USE write_netcdf

    IMPLICIT NONE
    INTEGER(kind=INT32) :: nx, ny, err
    CHARACTER(len=7) :: problem
    REAL(kind=REAL64), ALLOCATABLE :: rho(:,:), Ex(:,:), Ey(:,:), phi(:,:), path_data(:,:)
    REAL(kind=REAL64), dimension(2) :: particle_position, particle_velocity
    REAL(kind=REAL64) :: dx, dy
    
    CALL get_arguments(nx, ny, problem, dx, dy)

    ALLOCATE(rho(nx, ny))
    ALLOCATE(phi(0:nx+1,0:ny+1))
    ALLOCATE(Ex(nx,ny))
    ALLOCATE(Ey(nx,ny))
    phi = 0.0_REAL64

    CALL init_rho(problem, nx, ny, dx, dy, rho, particle_position, particle_velocity)

    !CALL Gauss Seidel

    !CALL Velocity Verlet

    CALL write_data(nx, ny, rho, phi, 'run_data.nc', Ex, Ey, path_data, err, problem)
    IF (err /= 0) STOP 'Error writing NetCDF file'

END PROGRAM main
