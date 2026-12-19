module epidemic_mod
    implicit none

    type :: walker
        integer :: x, y
        integer :: state
    end type walker

    contains

    subroutine init_walkers(walkers, n_grid, n_init_sick, n_init_immune)
        type(walker), intent(out) :: walkers(:)
        integer, intent(in) :: n_grid, n_init_sick, n_init_immune
        integer :: i, m 
        real :: r1, r2

        m = size(walkers)
        do i = 1, m 
            call random_number(r1)
            call random_number(r2)
            walkers(i)%x = int(r1 * n_grid) + 1
            walkers(i)%y = int(r2 * n_grid) + 1
            walkers(i)%state = 1
        end do

        do i = 1, min(n_init_sick, m)
            walkers(i)%state = 2
        end do

        do i = 1, min(n_init_sick, m) + 1, min(n_init_sick + n_init_immune, m)
            walker(i)%state = 3
        end do
    end subroutine init_walkers

    subroutine move_walkers(walkers, n_grid)
        type(walker), intent(inout) :: walkers(:)
        integer, intent(in) :: n_grid
        integer :: i, dir
        real :: r

        do i = 1, size(walkers)
            call random_number(r)
            dir = int(r * 5.0) + 1
            if (dir == 2) then
                walkers(i)%x = walkers(i)%x + 1
            else if (dir == 3) then
                walkers(i)%x = walkers(i)%x - 1
            else if (dir == 4) then
                walkers(i)%y = walkers(i)%y + 1
            else if (dir == 5) then
                walkers(i)%y = walkers(i)%y - 1
            end if
            walkers(i)%x = modulo(walkers(i)%x - 1, n_grid) + 1
            walkers(i)%y = modulo(walkers(i)%y - 1, n_grid) + 1
        end do
    end subroutine move_walkers

end module epidemic_mod