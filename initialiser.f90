!Author: Lily Lenton
MODULE initialiser
    USE, intrinsic :: iso_fortran_env
    CONTAINS
    SUBROUTINE get_arguments(nx, ny, problem, dx, dy)
        !This subroutine sets up the inital user inputted vraiables using the command_line module

        !PARAMETERS
        !nx, ny (int32): define shape of grid
        !problem (character len=7): initial condition parameter
        !dx, dy (real64): defines step size in real space between grid points

        !UPDATES
        !nx, ny, problem, dx and dy based on user inputs

        USE command_line
        IMPLICIT NONE
        REAL(kind=REAL64), INTENT(OUT) :: dx, dy
        INTEGER(kind=INT32), INTENT(OUT) :: nx, ny
        LOGICAL :: success
        CHARACTER(len=7), INTENT(OUT) :: problem
        
        CALL parse_args
        success = get_arg("nx", nx)
        IF(success) THEN
            PRINT*, "Got arg nx of ", nx, " as a int"
        ELSE
            ERROR STOP "ERROR: Failed to get arg nx as a int, make sure input is of the form nx=int"
        END IF
        success = get_arg("ny", ny)
        IF(success) THEN
            PRINT*, "Got arg ny of ", ny, " as a int"
        ELSE
            ERROR STOP "ERROR: Failed to get arg ny as a int, make sure input is of the form ny=int"
        END IF
        success = get_arg("problem", problem)
        IF(success) THEN
            PRINT*, "Got arg problem of ", problem, " as a string"
        ELSE
            ERROR STOP "ERROR: Failed to get arg problem as a string, make sure input is of the form problem=string"
        END IF

        IF (nx <= 0 .OR. ny <=0) THEN
            ERROR STOP "ERROR: please choose integers greater than 0 for nx and ny"
        END IF

        dx = 2.0_REAL64/nx
        dy = 2.0_REAL64/ny

    END SUBROUTINE get_arguments


    SUBROUTINE init_rho(problem, nx, ny, dx, dy, rho, initial_particle_position, initial_particle_velocity)
        !This subroutine creates the initial grid for rho based on the initial problem given by the user
        !and initialises the particles position and velocity

        !PARAMETERS
        !nx, ny (int32): define shape of grid
        !problem (character len=7): initial condition parameter
        !dx, dy (real64): defines step size in real space between grid points
        !rho (real64 grid(nx,ny)): 2d array containing rho values
        !particle_position, particle_velocity (1d array with 2 elements)

        !UPDATES
        !rho, particle_position, particle_velocity

        IMPLICIT NONE
        INTEGER(kind=INT32), INTENT(IN) :: nx, ny
        CHARACTER(len=7), INTENT(IN) :: problem
        REAL(kind=REAL64), INTENT(OUT) :: rho(nx, ny)
        REAL(kind=REAL64), dimension(2), INTENT(OUT) :: initial_particle_position, initial_particle_velocity
        INTEGER(kind=INT32) :: i,j
        REAL(kind=REAL64), INTENT(IN) :: dx, dy
        REAL(kind=REAL64) :: x, y
        
        IF (problem == 'null') THEN
            initial_particle_position = [0.0_REAL64, 0.0_REAL64]
            initial_particle_velocity = [0.1_REAL64, 0.1_REAL64]
            DO i = 1,nx
                DO j = 1,ny
                    rho(i,j) = 0.0_REAL64
                END DO
            END DO

        ELSE IF (problem == 'single') THEN
            initial_particle_position = [0.1_REAL64, 0.0_REAL64]
            initial_particle_velocity = [0.0_REAL64, 0.0_REAL64]
            DO i = 1,nx
                DO j = 1,ny
                    x = -1.0_REAL64+(i-0.5_REAL64)*dx
                    y = -1.0_REAL64+(j-0.5_REAL64)*dy
                    rho(i,j) = exp(-(x/0.1_REAL64)**2-(y/0.1_REAL64)**2)
                END DO
            END DO

        ELSE IF (problem == 'double') THEN
            initial_particle_position = [0.0_REAL64, 0.5_REAL64]
            initial_particle_velocity = [0.0_REAL64, 0.0_REAL64]
            DO i = 1,nx
                DO j = 1,ny
                    x = -1.0_REAL64+(i-0.5_REAL64)*dx
                    y = -1.0_REAL64+(j-0.5_REAL64)*dy
                    rho(i,j) = exp(-((x+0.25_REAL64)/0.1_REAL64)**2-((y+0.25_REAL64)/0.1_REAL64)**2)+&
                               exp(-((x-0.75_REAL64)/0.2_REAL64)**2-((y-0.75_REAL64)/0.2_REAL64)**2)
                END DO
            END DO

        ELSE
            ERROR STOP "ERROR: please choose null, single or double for problem"
        END IF
    END SUBROUTINE init_rho
END MODULE initialiser
