program fortsched_worker_main
    !! fortsched-worker HOST PORT FOLDER [NAME]
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortsched_task, only: is_hash
    use fortsched_worker, only: worker_options_t, worker_run
    implicit none
    character(len=*), parameter :: USAGE = 'Usage: fortsched-worker HOST PORT FOLDER [NAME]'//new_line('a')// &
        'Runs tasks of a scheduler until it says stop. With NAME the variable FORTSCHED_WORKER_KEY holds the key,'// &
        new_line('a')//'64 hexadecimal digits.'
    type(worker_options_t) :: options
    type(string_list_t) :: arguments
    type(status_t) :: status
    character(len=65) :: digits
    integer :: port, i, byte, iostat

    call program_arguments(arguments)
    iostat = 1
    if (arguments%n == 3 .or. arguments%n == 4) read (arguments%items(2)%s, *, iostat=iostat) port
    if (iostat /= 0) then
        write (error_unit, '(a)') USAGE
        error stop 2, quiet=.true.
    end if
    options%folder = arguments%items(3)%s
    if (arguments%n == 4) then
        options%name = arguments%items(4)%s
        call get_environment_variable('FORTSCHED_WORKER_KEY', digits)
        if (.not. is_hash(trim(digits))) then
            write (error_unit, '(a)') 'fortsched-worker: FORTSCHED_WORKER_KEY is not 64 small hexadecimal digits'
            error stop 2, quiet=.true.
        end if
        allocate (character(len=32) :: options%key)
        do i = 1, 32
            read (digits(2*i - 1:2*i), '(z2)') byte
            options%key(i:i) = achar(byte)
        end do
    end if
    call worker_run(arguments%items(1)%s, port, options, status)
    if (status%ok()) stop
    write (error_unit, '(a)') 'fortsched-worker: '//status%message
    error stop 1, quiet=.true.
end program fortsched_worker_main
