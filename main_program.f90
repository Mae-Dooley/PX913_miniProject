! Author:
! Date created:
! Last edited:
! Description: Main program to assemble to modules and execute the flow
PROGRAM main

    USE, intrinsic :: iso_fortran_env
    USE command_line
    USE initialiser

    IMPLICIT NONE
    INTEGER(kind=INT32) :: nx, ny
    CHARACTER(len=7) :: problem
    REAL(kind=REAL64), ALLOCATABLE :: rho(:,:)
    REAL(kind=REAL64), dimension(2) :: particle_position, particle_velocity
    REAL(kind=REAL64) :: dx, dy
    
    CALL get_arguments(nx, ny, problem, dx, dy)
    ALLOCATE(rho(nx, ny))
    CALL init_rho(problem, nx, ny, dx, dy, rho, particle_position, particle_velocity)

END PROGRAM main
