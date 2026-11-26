!Untested code to write the data to a .nc file
MODULE write_netcdf
    USE ISO_FORTRAN_ENV
    USE netcdf
    IMPLICIT NONE
    TYPE run_data
    !Creating the Type for all of the run data
        CHARACTER(LEN=20)   :: model_name = 'electrostatic'
        INTEGER(kind=int32) :: nx = 0      
        INTEGER(kind=int32) :: ny = 0       
        CHARACTER(LEN=7)    :: problem = ' '
    END TYPE run_data
    CONTAINS
    SUBROUTINE write_data(nx, ny, rho, phi, filename, Ex, Ey, path_data, ierr, problem)
        !This subroutine writes rho, phi, Ex, Ey, and path data to a .nc file

        !PARAMETERS:
        !nx, ny (INT32): define the size of the grid
        !rho, Ex, Ey (REAL64) (grid(nx,ny))
        !phi (REAL64) (grid(0:nx+1,0:ny+1))
        !path_data (REAL64) (grid(7,1001))
        !ierr (ineger) for errors
        !problem (character)

        REAL(kind=REAL64), INTENT(IN), DIMENSION(:,:) :: rho, Ex, Ey
        REAL(kind=REAL64), INTENT(IN) :: phi(0:,0:)
        REAL(kind=REAL64), INTENT(IN), DIMENSION(:,:) :: path_data
        INTEGER(kind=INT32), INTENT(IN) :: nx, ny
        CHARACTER(LEN=*), INTENT(IN) :: filename, problem
        INTEGER, PARAMETER :: ndim_grid = 2, ndim_t = 1
        INTEGER, DIMENSION(ndim_grid) :: size_grid, dim_id_grid
        INTEGER, DIMENSION(ndim_t) :: size_t, dim_id_t
        CHARACTER(LEN=1), DIMENSION(ndim_grid) :: dim_grid=(/"x", "y" /)
        CHARACTER(LEN=1), DIMENSION(ndim_t) :: dim_t=(/"t"/)
        INTEGER :: ierr, var_id_rho, var_id_phi, var_id_Ex, var_id_Ey, var_id_t, var_id_xx
        INTEGER :: var_id_xy, var_id_vx, var_id_vy, var_id_ax, var_id_ay, i, file_id
        TYPE(run_data) :: run
        INTENT(OUT) :: ierr

        run%nx = nx
        run%ny = ny
        run%problem = problem

        ierr = nf90_create(filename, NF90_CLOBBER, file_id)
        size_grid = SHAPE(rho)
        size_t = SIZE(path_data, 2)

        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        !Puts the metadata into the file with the model settings.
        ierr = nf90_put_att(file_id, NF90_GLOBAL, "model_name", TRIM(run%model_name))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_att(file_id, NF90_GLOBAL, "nx", run%nx)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_att(file_id, NF90_GLOBAL, "ny", run%ny)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_att(file_id, NF90_GLOBAL, "problem", run%problem)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        DO i = 1, ndim_grid
            ierr = nf90_def_dim(file_id, dim_grid(i), size_grid(i), dim_id_grid(i))
            IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF
        END DO

        DO i = 1, ndim_t
            ierr = nf90_def_dim(file_id, dim_t(i), size_t(i), dim_id_t(i))
            IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF
        END DO

        !Defining the variable types
        ierr = nf90_def_var(file_id, "rho", NF90_DOUBLE, dim_id_grid, var_id_rho)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "phi", NF90_DOUBLE, dim_id_grid, var_id_phi)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "Ex", NF90_DOUBLE, dim_id_grid, var_id_Ex)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "Ey", NF90_DOUBLE, dim_id_grid, var_id_Ey)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "t", NF90_DOUBLE, dim_id_t, var_id_t)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "xx", NF90_DOUBLE, dim_id_t, var_id_xx)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "xy", NF90_DOUBLE, dim_id_t, var_id_xy)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "vx", NF90_DOUBLE, dim_id_t, var_id_vx)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "vy", NF90_DOUBLE, dim_id_t, var_id_vy)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "ax", NF90_DOUBLE, dim_id_t, var_id_ax)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_def_var(file_id, "ay", NF90_DOUBLE, dim_id_t, var_id_ay)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        !Finish defining the metadata
        ierr = nf90_enddef(file_id)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        !Writing the variables to the file
        ierr = nf90_put_var(file_id, var_id_rho, rho)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_phi, phi(1:nx,1:ny))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_Ex, Ex)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_Ey, Ey)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_t, path_data(1,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_xx, path_data(2,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_xy, path_data(3,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_vx, path_data(4,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_vy, path_data(5,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_ax, path_data(6,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        ierr = nf90_put_var(file_id, var_id_ay, path_data(7,:))
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

        !Closing file
        ierr = nf90_close(file_id)
        IF (ierr /= nf90_noerr) THEN; PRINT*, TRIM(nf90_strerror(ierr)); RETURN; END IF

    END SUBROUTINE write_data
END MODULE write_netcdf