!Author Quinn Thomazin

module gauss_seidel
!Functions required for the gauss seidel algorithm
    use iso_fortran_env
    implicit none
    private 
    public iterate_phi
    real(kind=REAL64), parameter :: tolerance = 1e-5_REAL64
    contains 
    !Calculates the big fractions that can be used in both the error and drms at a given cell
    function big_fractions_calc(phi_subgrid, dx, dy) result(big_fractions)
        real(kind=REAL64), intent(in) :: dx,dy
        real(kind=REAL64), intent(in), dimension(3,3) :: phi_subgrid
        real(kind=REAL64) :: big_fractions
        !The two big fractions in the e_tot calculations for a given element
        big_fractions = ((phi_subgrid(1,2)-2*phi_subgrid(2,2)+phi_subgrid(3,2)) / (dx**2)) &
        + ((phi_subgrid(2,1)-2*phi_subgrid(2,2)+phi_subgrid(2,3)) / (dy**2))
    end function

    
    function error_drms(rho_grid, phi_grid, dx, dy) result(ratio)
    !Calculates error and drms for the whole grid and returns their ratio
        real(kind=REAL64), dimension(:,:), intent(in) :: rho_grid, phi_grid
        real(kind=REAL64), intent(in) :: dx,dy
        real(kind=REAL64) :: error, drms, ratio, N
        integer :: height, width, iloop, jloop
        !Making arrays with calculated values in to sum over later
        real(kind=REAL64), dimension(:,:), allocatable :: fractions_grid, error_grid
        width = size(phi_grid,1) 
        height = size(phi_grid,2) 
        N = real((width - 2.0_REAL64) * (height - 2.0_REAL64), REAL64)
        allocate(fractions_grid(2:width-1, 2:height-1), error_grid(2:width-1, 2:height-1))
        do iloop = 2,width-1 
            do jloop = 2,height-1
                !Add the fractions values to the fractions grid
                fractions_grid(iloop,jloop) = big_fractions_calc(&
                phi_grid(iloop-1:iloop+1, jloop-1:jloop+1), dx, dy)
                !Subtract the charge density, which is needed in the error but not drms 
                !and take absolute value
                error_grid(iloop,jloop) = abs(fractions_grid(iloop,jloop) - rho_grid(iloop-1,jloop-1))
            end do
        end do
        !sum over grids
        error = sum(error_grid)
        drms = sqrt((1.0_REAL64/N) * sum(fractions_grid**2))

        !If drms is zero then set it to be very small to avoid zero division
        if (drms == 0.0_REAL64) then 
            drms = 1e-8_REAL64
        end if

        ratio = error/drms
    end function

    subroutine iterate_phi(rho_grid, phi_grid, dx, dy)
    !Iterates through the grid to update according to gauss seidel until the ratio of error to
    !drms is below the tolerance
        real(kind=REAL64), dimension(:,:), intent(in) :: rho_grid
        real(kind=REAL64), dimension(:,:) :: phi_grid
        real(kind=REAL64), intent(in) :: dx,dy
        !Once escape is true, exit all loops
        logical :: escape = .false.
        integer :: height, width, i, j, count

        real(kind=REAL64) :: err 

        width = size(phi_grid,1)
        height = size(phi_grid,2)

        count = 0
        do while (.not. escape) 
            count = count + 1
            print '(A, I5)', 'Guass Seidel iteration: ', count
            do i = 2,width - 1
                do j = 2, height - 1
                    !Update calculation
                    phi_grid(i,j) = -((rho_grid(i-1,j-1) - ((phi_grid(i+1,j) + phi_grid(i-1,j))/(dx**2)) - &
                    ((phi_grid(i,j+1) + phi_grid(i,j-1))/(dy**2)))/((2/(dx**2))+(2/(dy**2))))
                    !Recalculate ratio of error to drms after each update
                end do
            end do
            err = error_drms(rho_grid, phi_grid, dx,dy)
            print '(A, F13.6)', 'Error calculated: ', err
            if (err < tolerance) then
                escape = .true.
                print *, ''
                print '(A, I5, A)', "Method converged after: ", count, &
                " iterations."
                print *, ''
                exit
            end if
        end do
    end subroutine
end module
