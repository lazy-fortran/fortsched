program test_worker
    !! A scheduler in this program and workers that are copies of it. The jobs
    !! are copies too, with the libraries that Linux has mapped for this one.
    use, intrinsic :: iso_fortran_env, only: int64, error_unit, output_unit
    use fortstd_hash, only: sha256_string
    use fortstd_program
    use fortstd_status, only: status_t
    use fortstd_string, only: starts_with, str, string_list_t
    use fortstd_system
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortsched_immutable_store, only: immutable_store_init, immutable_store_put_blob, immutable_store_t
    use fortsched_task
    use fortsched_task_server
    use fortsched_worker, only: worker_options_t, worker_run
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64, MIB = 1048576_int64
    character(len=*), parameter :: LF = achar(10)
    character(len=32), parameter :: SECRET = 'thirty-two bytes that are secret'
    integer(int64), parameter :: LARGE_SIZE = 70*MIB     ! more than one answer brings
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(string_list_t) :: arguments
    type(immutable_store_t) :: store
    type(task_server_t) :: server
    type(task_file_t), allocatable :: program_files(:)
    character(len=:), allocatable :: base
    type(program_t) :: workers(2)

    call program_arguments(arguments)
    if (arguments%n > 0) then
        call act(arguments%items(1)%s)
        stop
    end if
    call test_suite_init(suite, 'fortsched_worker')
    if (.not. system_can(CAN_CONFINE)) then
        print '(a)', 'This system gives no program a root of its own.'
        call refusal()
    else
        call open_all()
        call result_of_a_task()
        call endings()
        call crash()
        call wrong_key()
        call close_all()
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    ! the other programs

    subroutine act(what)
        character(len=*), intent(in) :: what
        type(worker_options_t) :: options
        type(file_info_t) :: info
        character(len=:), allocatable :: text
        real, allocatable :: filled(:)
        real :: time
        integer :: port, k

        select case (what)
        case ('worker')
            read (arguments%items(2)%s, *) port
            options%folder = arguments%items(3)%s
            options%name = arguments%items(4)%s
            options%key = arguments%items(5)%s
            options%patience = 3*SECOND
            call worker_run('127.0.0.1', port, options, status)
            if (.not. status%ok()) then
                write (error_unit, '(a)') status%message
                error stop 1, quiet=.true.
            end if
        case ('show')
            print '(a)', 'arguments ['//arguments%items(2)%s//'] ['//arguments%items(3)%s//']'
            call program_variables()
            call file_info('/data/in put.txt', info, status)
            print '(a,i0,1x,o0)', 'input ', info%modified/SECOND, info%permissions
            call file_info('/data', info, status)
            print '(a,i0,1x,o0)', 'folder ', info%modified/SECOND, info%permissions
            call file_info('/data/large', info, status)
            print '(a,i0)', 'large ', info%size
            call file_read_all('../data/in put.txt', text, status)
            print '(a)', text
            call file_write_all('/tmp/t', 'x', status)
            print '(a,l1)', 'tmp ', status%ok()
            call folder_create('/work/out/deep', status, parents=.true.)
            call file_write_all('/work/out/deep/file', 'deep', status)
            call file_write_all('/work/out/tool', 'tool', status, permissions=int(o'700'))
            call file_write_all('/work/other', 'other', status)
            call link_create('/work/other', '/work/out/link', status)
            call link_create('../../../../work/other', '/work/out/up', status)
            call link_create('deep', '/work/out/link to folder', status)
            call link_create('/etc/hostname', '/work/out/outside', status)
            call link_create('round', '/work/out/round', status)
            call link_create('/work/out', '/linked', status)
            flush (output_unit)
            write (error_unit, '(a)') 'message'
            stop 3, quiet=.true.
        case ('wait')
            call file_write_all('/work/started', 'x', status)
            call time_sleep(60*SECOND)
        case ('compute')
            do
                call cpu_time(time)
                if (time > 60) exit
            end do
        case ('fill')
            allocate (filled(int(300*MIB/4)))
            do k = 1, size(filled)
                filled(k) = 1.0
            end do
            call time_sleep(60*SECOND)
            print *, filled(7)
        case ('write')
            text = repeat('x', int(MIB))
            do k = 1, 10000
                call file_write_all('/work/much', text, status)
            end do
        case ('large output')
            do k = 1, 30000
                print '(a,i0.8)', 'line ', k
            end do
        case ('kill')
            call kill_self()
        end select
    end subroutine act

    subroutine kill_self()
        interface
            subroutine c_abort() bind(C, name='abort')
            end subroutine c_abort
        end interface
        call c_abort()
    end subroutine kill_self

    subroutine program_variables()
        type(string_list_t) :: list
        integer :: i
        call environment_copy(list)
        do i = 1, list%n
            print '(a)', 'variable '//list%items(i)%s
        end do
    end subroutine program_variables

    ! helpers

    subroutine refusal()
        type(worker_options_t) :: options
        options%folder = '.'
        call worker_run('127.0.0.1', 1, options, status)
        call check(.not. status%ok(), 'the worker says so')
    end subroutine refusal

    subroutine put(source, path, is_executable, file)
        character(len=*), intent(in) :: source, path
        logical, intent(in) :: is_executable
        type(task_file_t), intent(out) :: file
        type(file_info_t) :: info
        integer :: code
        call immutable_store_put_blob(store, source, file%content%hash, code)
        if (code /= 0) error stop 'cannot store a file'
        call file_info(source, info, status)
        file%content%size = info%size
        file%path = path
        file%is_executable = is_executable
    end subroutine put

    subroutine find_program_files()
        !! The first number of a library's version belongs to its name.
        character(len=:), allocatable :: own, name, path
        character(len=4096) :: line
        type(task_file_t) :: file
        integer :: unit, iostat, first, last
        call program_own(own, status)
        allocate (program_files(1))
        call put(own, 'bin/self', .true., program_files(1))
        open (newunit=unit, file='/proc/self/maps', status='old', action='read')
        do
            read (unit, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            first = index(line, '/')
            if (first == 0 .or. index(line, '.so') == 0) cycle
            name = trim(line(first:))
            path = 'lib/'//name(index(name, '/', back=.true.) + 1:)
            last = index(path, '.so.')
            if (last > 0) then
                first = index(path(last + 4:), '.')
                if (first > 0) path = path(:last + 2 + first)
            end if
            if (any_has(path)) cycle
            call put(name, path, .true., file)
            program_files = [program_files, file]
            if (.not. starts_with(path, 'lib/ld-')) cycle
            file%path = 'lib64/'//path(5:)
            program_files = [program_files, file]
        end do
        close (unit)
    end subroutine find_program_files

    logical function any_has(path)
        character(len=*), intent(in) :: path
        integer :: i
        any_has = .true.
        do i = 1, size(program_files)
            if (program_files(i)%path == path) return
        end do
        any_has = .false.
    end function any_has

    function task_of(a, b, c) result(task)
        character(len=*), intent(in) :: a
        character(len=*), intent(in), optional :: b, c
        type(task_t) :: task
        type(string_list_t) :: systems
        call own_systems(systems)
        task%system = systems%items(1)%s
        task%folder = 'work'
        call task%arguments%push('/bin/self')
        call task%arguments%push(a)
        if (present(b)) call task%arguments%push(b)
        if (present(c)) call task%arguments%push(c)
        call task%variables%push('LD_LIBRARY_PATH=/lib')
        task%files = program_files
    end function task_of

    subroutine own_systems(systems)
        use fortsched_worker, only: worker_systems
        type(string_list_t), intent(out) :: systems
        call worker_systems(systems)
    end subroutine own_systems

    subroutine start_worker(run, name, key)
        type(program_t), intent(out) :: run
        character(len=*), intent(in) :: name, key
        type(job_t) :: job
        call program_own(job%program, status)
        call job%arguments%push('worker')
        call job%arguments%push(str(server%port))
        call job%arguments%push(base//'/worker')
        call job%arguments%push(name)
        call job%arguments%push(key)
        call program_start(run, job, status)
        call check(status%ok(), 'start a worker')
    end subroutine start_worker

    subroutine open_all()
        integer :: code, i
        call folder_create_temporary('fortsched-worker', base, status)
        if (.not. status%ok()) error stop 'no temporary folder'
        call immutable_store_init(store, base//'/store', code)
        if (code /= 0) error stop 'no store'
        call find_program_files()
        call task_server_open(server, base//'/store', status)
        do i = 1, 2
            call task_server_admit(server, 'w'//str(i), SECRET, status)
            call start_worker(workers(i), 'w'//str(i), SECRET)
        end do
    end subroutine open_all

    subroutine close_all()
        type(program_result_t) :: result
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer :: i
        call task_server_close(server, status, patience=2*SECOND)
        do i = 1, 2
            call program_result(workers(i), result, status, wait=.true.)
            call check(result%exit_code == 0, 'the worker ends when the scheduler says so')
            call program_close(workers(i), status)
        end do
        call folder_list(base//'/worker/jobs', names, kinds, status)
        call check(status%ok() .and. names%n == 0, 'nothing of the jobs is left')
        call folder_remove_tree(base, status)
        call check(status%ok(), 'nobody uses the folder any more')
    end subroutine close_all

    subroutine run(task, limits, ended)
        type(task_t), intent(in) :: task
        type(task_limits_t), intent(in) :: limits
        type(ended_task_t), intent(out) :: ended
        character(len=64) :: key
        logical :: found
        call task_server_add(server, task, limits, key, status)
        call check(status%ok(), 'add a task')
        call task_server_wait(server, ended, found, status, 40*SECOND)
        call check(found .and. ended%key == key, 'the task has ended')
        if (.not. found) ended%report%text = ''
    end subroutine run

    ! tests

    subroutine result_of_a_task()
        type(task_t) :: task
        type(ended_task_t) :: ended
        type(task_result_t) :: result
        type(file_t) :: large
        character(len=:), allocatable :: output, text
        logical :: ok

        call file_write_all(base//'/input', 'some data', status)
        call file_open(large, base//'/large', OPEN_WRITE, status, MUST_CREATE)
        call file_write_at(large, LARGE_SIZE - 1, 'x', 1_int64, status)
        call file_close(large, status)
        task = task_of('show', 'two words', 'two'//LF//'lines')
        call task%variables%push('A=b c')
        block
            type(task_file_t) :: file
            call put(base//'/input', 'data/in put.txt', .false., file)
            task%files = [task%files, file]
            call put(base//'/large', 'data/large', .false., file)
            task%files = [task%files, file]
        end block
        call task%outputs%push('work/out')
        call task%outputs%push('work/out/deep')
        call task%outputs%push('linked')
        call task%outputs%push('linked/tool')
        call task%outputs%push('missing')
        call run(task, task_limits_t(), ended)
        call check(ended%report%ended == ENDED_RESULT, 'a result: '//ended%report%text)
        output = 'arguments [two words] [two'//LF//'lines]'//LF//'variable A=b c'//LF// &
            'variable LD_LIBRARY_PATH=/lib'//LF//'input 315532800 644'//LF//'folder 315532800 755'//LF// &
            'large '//str(LARGE_SIZE)//LF//'some data'//LF//'tmp T'//LF
        text = 'result 1'//LF//'task '//ended%key//LF//'end exit 3'//LF// &
            'stdout '//sha256_string(output)//' '//str(len(output))//LF// &
            'stderr '//sha256_string('message'//LF)//' 8'//LF// &
            line_of('x', 'tool', 'linked/tool')//line_of('-', 'deep', 'work/out/deep/file')// &
            line_of('-', 'other', 'work/out/link')//line_of('x', 'tool', 'work/out/tool')// &
            line_of('-', 'other', 'work/out/up')
        call test_assert_equal_str(suite, text, ended%report%text, 'the result, byte for byte')
        call result_read(ended%report%text, result, ok)
        if (.not. ok) return
        call file_read_all(base//'/store/blobs/sha256/'//result%output%hash(1:2)//'/'//result%output%hash, text, status)
        call test_assert_equal_str(suite, output, text, 'its output has arrived')
        call check(ended%report%wall > 0 .and. ended%report%memory > 0, 'time and memory')

        call run(task_of('large output'), task_limits_t(), ended)
        call result_read(ended%report%text, result, ok)
        call check(ok .and. result%output%size == 30000*14, 'more output than a pipe holds')
    end subroutine result_of_a_task


    function line_of(mode, content, path) result(line)
        character(len=*), intent(in) :: mode, content, path
        character(len=:), allocatable :: line
        line = 'file '//mode//' '//sha256_string(content)//' '//str(len(content))//' '//str(len(path))//' '//path//LF
    end function line_of

    subroutine endings()
        type(ended_task_t) :: ended
        type(task_t) :: task

        call run(task_of('wait'), task_limits_t(wall=300000), ended)
        call expect_limit(ended, 'wall')
        call check(ended%report%wall >= 300000 .and. ended%report%wall < 5000000, 'time until the limit')
        call run(task_of('compute'), task_limits_t(processor=200000), ended)
        call expect_limit(ended, 'processor')
        call check(ended%report%processor > 200000 .and. ended%report%processor < 5000000, 'its processor time')
        call run(task_of('fill'), task_limits_t(memory=100*MIB), ended)
        call expect_limit(ended, 'memory')
        call run(task_of('write'), task_limits_t(written=20*MIB), ended)
        call expect_limit(ended, 'written')
        call run(task_of('large output', 'again'), task_limits_t(written=1000), ended)
        call expect_limit(ended, 'written')
        call run(task_of('kill'), task_limits_t(), ended)
        call check(index(ended%report%text, LF//'end signal 6'//LF) > 0, 'a signal')
        task = task_of('show')
        task%files(1)%path = 'bin/other'
        call run(task, task_limits_t(), ended)
        call check(ended%report%ended == ENDED_FAILURE .and. ended%attempts == 3, 'a program that is missing')
    end subroutine endings

    subroutine expect_limit(ended, name)
        type(ended_task_t), intent(in) :: ended
        character(len=*), intent(in) :: name
        call check(ended%report%ended == ENDED_LIMIT, 'a limit ends the job: '//name)
        call test_assert_equal_str(suite, name, ended%report%text, 'this one')
    end subroutine expect_limit

    subroutine crash()
        !! A worker is killed while its job runs. Its next start cleans up.
        type(program_t) :: victim
        type(program_result_t) :: result
        type(worker_options_t) :: options
        type(task_server_t) :: other
        type(ended_task_t) :: ended
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        character(len=64) :: key
        logical :: found, has_started
        integer :: i, k, port

        call task_server_open(other, base//'/store', status)
        call task_server_admit(other, 'v', SECRET, status)
        port = server%port
        server%port = other%port
        call start_worker(victim, 'v', SECRET)
        call task_server_add(other, task_of('wait'), task_limits_t(), key, status)
        has_started = .false.
        do i = 1, 100
            call task_server_wait(other, ended, found, status, SECOND/10)
            call folder_list(base//'/worker/jobs', names, kinds, status)
            do k = 1, names%n
                if (file_exists(base//'/worker/jobs/'//names%items(k)%s//'/root/work/started')) has_started = .true.
            end do
            if (has_started) exit
        end do
        call check(has_started, 'the job runs')
        call program_stop(victim, status)
        call program_result(victim, result, status, wait=.true.)
        call program_close(victim, status)
        call folder_list(base//'/worker/jobs', names, kinds, status)
        call check(names%n == 3, 'the folder of the killed worker is still there')
        call task_server_close(other, status)
        ! nobody listens there any more, so this one ends after cleaning up
        call start_worker(victim, 'v', SECRET)
        call program_result(victim, result, status, wait=.true.)
        call check(result%exit_code == 1, 'without a scheduler a worker ends')
        call program_close(victim, status)
        call folder_list(base//'/worker/jobs', names, kinds, status)
        call check(names%n == 2, 'the next worker has cleaned up')
        server%port = port
    end subroutine crash

    subroutine wrong_key()
        type(program_t) :: stranger
        type(program_result_t) :: result
        type(ended_task_t) :: ended
        logical :: found, has_ended
        integer :: i
        call start_worker(stranger, 'w1', SECRET(2:)//'x')
        has_ended = .false.
        do i = 1, 100
            call task_server_wait(server, ended, found, status, SECOND/20)
            call program_result(stranger, result, status)
            has_ended = status%ok()
            if (has_ended) exit
        end do
        call check(has_ended .and. result%exit_code == 1, 'a wrong key is refused at once')
        call program_close(stranger, status)
    end subroutine wrong_key

end program test_worker
