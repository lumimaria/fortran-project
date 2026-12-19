program epidemic_sim
    use epidemic_mod
    implicit none

    integer :: n_grid, n_walkers, n_steps, n_sick0, n_imm0
    integer :: step, n_h, n_s, n_im
    real :: p_c, p_h
    type(walker), allocatable :: walkers(:)

    open(unit = 10, file = "input.dat", status = "old", action = "read")
    read(10, *) n_grid, n_walkers, n_steps, n_sick0, n_imm0, p_c, p_h
    close(10)

    if (n_grid <= 0 .or. n_walkers <= 0) then
        print *, "Error: invaldi input parameters"
        stop 1
    end if

    allocate(walkers(n_walkers))
    call init_walkers(walkers, n_grid, n_sick0, n_imm0)

    open(unit = 20, file = "output.dat", status = "replace", action = "write")
    open(unit = 30, file = "traj.xyz", status = "replace", action = "write")
    write(20, "(a)") "#step, healthy, sick, immune"

    do step = 1, n_steps
        call move_walkers(walkers, n_grid)
        call update_diseases(walkers, p_c, p_h)
        call count_states(walkers, n_h, n_s, n_im)
        write(20, "(i0,3(1x,i0))") step, n_h, n_s, n_im
        if (mod(step, 5) == 0 .or. step == 1) then
            call write_xyz_step(30, walkers, step, n_grid)
        end if
    end do

    close(20)
    close(30)
    deallocate(walkers)
    
end program epidemic_sim