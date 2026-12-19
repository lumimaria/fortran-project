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
            walkers(i)%state = 3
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

    subroutine update_diseases(walkers, p_c, p_h)
        type(walker), intent(inout) :: walkers(:)
        real, intent(in) :: p_c, p_h
        integer :: i, j, m 
        logical :: has_sick_neighbor
        real :: r
        integer, allocatable :: next_state(:)

        m = size(walkers)
        allocate(next_state(m))
        next_state = walkers%state

        do i = 1, m 
            if (walkers(i)%state == 1) then
                has_sick_neighbor = .false.
                do j = 1, m 
                    if (walkers(j)%state == 2) then
                        if (walkers(j)%state == walkers(i)%state .and. walkers(j)%y == walkers(i)%y) then
                            has_sick_neighbor = .true.
                            exit
                        end if
                    end if
                end do
                if (has_sick_neighbor) then
                    call random_number(r)
                    if (r < p_c) next_state(i) = 2
                end if 
            else if (walkers(i)%state == 2) then
                call random_number(r)
                if (r < p_h) next_state = 2
            end if 
        end do

        walkers%state = next_state
        deallocate(next_state)
    end subroutine update_diseases

    subroutine count_states(walkers, n_h, n_s, n_im)
        type(walker), intent(in) :: walkers(:)
        integer, intent(out) :: n_h, n_s, n_im
        integer :: i 

        n_h = 0; n_s = 0; n_im = 0
        do i = 1, size(walkers)
            if (walkers(i)%state == 1) n_h = n_h + 1
            if (walkers(i)%state == 2) n_s = n_s + 1
            if (walkers(i)%state == 3) n_im = n_im + 1
        end do
    end subroutine count_states

    subroutine write_xyz_step(unit_id, walkers, step, n_grid)
        type(walker), intent(in) :: walkers(:)
        integer, intent(in) :: unit_id, step, n_grid
        integer :: i, m 

        m = size(walkers)
        write(unit_id, "(i0)") m
        write(unit_id, "(a,i0,a,i0)") "#step ", step, " N=", n_grid
        do i = 1, m 
            write(unit_id, '(i0,1x,f6.1,1x,f6.1,1x,f6.1)') walkers(i)%state, real(walkers(i)%x), real(walkers(i)%y), 0.0
        end do
    end subroutine write_xyz_step

end module epidemic_mod
