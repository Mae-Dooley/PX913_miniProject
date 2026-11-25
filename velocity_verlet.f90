!-------------------------------------------------------------------------------
!Author: Mae Dooley
!Date Created: 25/11/26
!Last Edited: 25/11/26
!Description: Module to calculate the time evolution of a particle in an 
!electric field
!-------------------------------------------------------------------------------
module velocity_verlet
    use iso_fortran_env

    implicit none

    private 
    public generate_electric_field, generate_particle_path
    
    !The charge is specified to be -1
    real(kind=REAL64), parameter :: q = -1.0_REAL64

    contains 

    !Routine to make the electric field arrays Ex and Ey
    subroutine generate_electric_field(Ex, Ey, phi, dx, dy)
        !Ex and Ey must be the same size and will be overwritten to hold the 
        !electric field in x and y.
        !Provide phi as a 2d array that is 2 bigger than Ex on each axis
        !dx and dy step sizes in the grid x and y
        real(kind=REAL64), dimension(:, :), intent(out) :: Ex, Ey
        !remap the lower bound to zero for phi
        real(kind=REAL64), dimension(0:, 0:), intent(in) :: phi 
        real(kind=REAL64), intent(in) :: dx, dy

        integer :: width, height, i, j

        width = size(Ex, 1)
        height = size(Ex, 2)

        do i = 1, width
            do j = 1, height
                Ex(i, j) = (phi(i + 1, j) - phi(i - 1, j)) / (2 * dx)
                Ey(i, j) = (phi(i, j + 1) - phi(i, j - 1)) / (2 * dy)
            end do 
        end do
    end subroutine

    !Given a position and a grid cell size, return the cell index the position 
    !lies in
    function pos_to_index(pos, dx) result(index)
        real(kind=REAL64), intent(in) :: pos, dx
        integer :: index

        index = floor((pos - 1.0_REAL64) / dx) + 1
    end function

    !Given initial conditions, copute the path the particle takes over the time 
    !steps and output the positions, velocities and accelerations
    function generate_particle_path(Ex, Ey, init_pos, init_vel, dx, dy, &
                                                num_steps, dt) result(path_data)
        !Ex and Ey must be the same size and real.
        !Initial position must be from -1 to 1 and real.
        !num steps and dt passed for adaptability.
        !Output is a 2d array with columns representing time, positions, 
        !velocities and accelerations.
        !Column 1 is time, column 2 is position x, column 3 is position y etc. 
        real(kind=REAL64), dimension(:, :), intent(in) :: Ex, Ey
        real(kind=REAL64), dimension(2), intent(in) :: init_pos, init_vel
        integer, intent(in) :: num_steps
        real(kind=REAL64), intent(in) :: dx, dy, dt
        real(kind=REAL64), dimension(:, :), allocatable :: path_data
        
        real(kind=REAL64), dimension(2) :: init_acc

        integer, dimension(2) :: pos_index
        integer :: i
        !For index readability I will define the column indecies below
        integer, parameter :: t=1, xx=2, xy=3, vx=4, vy=5, ax=6, ay=7

        allocate(path_data(7, num_steps))

        !Find the grid cell the particle is in
        pos_index(1) = pos_to_index(init_pos(1), dx)
        pos_index(2) = pos_to_index(init_pos(2), dy)

        !Set the initial acceleration
        init_acc(1) = q * Ex(pos_index(1), pos_index(2))
        init_acc(2) = q * Ey(pos_index(1), pos_index(2))

        !save the initial conditions to the output array
        path_data(t, 1) = 0.0_REAL64
        path_data(xx, 1) = init_pos(1)
        path_data(xy, 1) = init_pos(2)
        path_data(vx, 1) = init_vel(1)
        path_data(vy, 1) = init_vel(2)
        path_data(ax, 1) = init_acc(1)
        path_data(ay, 1) = init_acc(2)

        !Compute the velocity verlet algorithm
        do i = 2, num_steps
            !Set time
            path_data(t, i) = path_data(t, i - 1) + dt 
            
            !Iterate position
            path_data(xx, i) = path_data(xx, i - 1) &
                             + path_data(vx, i - 1) * dt &
                             + (0.5_REAL64) * path_data(ax, i - 1) * dt * dt
            path_data(xy, i) = path_data(xy, i - 1) &
                             + path_data(vy, i - 1) * dt & 
                             + (0.5_REAL64) * path_data(ay, i - 1) * dt * dt
            
            !Iterate acceleration
            pos_index(1) = pos_to_index(path_data(xx, i), dx)
            pos_index(2) = pos_to_index(path_data(xy, i), dy)

            path_data(ax, i) = q * Ex(pos_index(1), pos_index(2))
            path_data(ay, i) = q * Ey(pos_index(1), pos_index(2))

            !Iterate velocity
            path_data(vx, i) = path_data(vx, i - 1) &
            + dt * (path_data(ax, i) + path_data(ax, i - 1)) / 2.0_REAL64
            path_data(vy, i) = path_data(vy, i - 1) &
            + dt * (path_data(ay, i) + path_data(ay, i - 1)) / 2.0_REAL64
        end do

    end function

end module