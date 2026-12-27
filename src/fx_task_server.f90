module fx_task_server
    !! A scheduler with its workers on the network. The program that has the
    !! tasks runs it itself: it adds tasks and calls `task_server_wait`, which
    !! serves all connections from one queue until a task has ended.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, listener_t, network_close, network_listen
    use fortstd_program, only: event_t, queue_t, queue_accept, queue_close, queue_open, queue_read, &
        queue_remove, queue_wait, queue_write, EVENT_CLOSED, EVENT_CONNECTED, EVENT_DATA, EVENT_NONE, &
        EVENT_WRITTEN
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT
    use fortstd_system, only: time_steady
    use fortweb_message, only: answer_text, http_message_t, http_parser_t, status_phrase, &
        PARSER_HAS_MESSAGE, PARSER_REFUSES
    use fx_scheduler
    use fx_task, only: task_limits_t, task_t
    implicit none
    private

    public :: task_server_open, task_server_admit, task_server_add, task_server_wait, task_server_close
    public :: ended_task_t, task_limits_t, task_t

    integer, parameter :: LISTENER_TAG = 0
    integer(int64), parameter :: LARGEST_VALUE = 1073741824_int64
    integer(int64), parameter :: LOOK_AFTER = 1000000000_int64      ! nanoseconds between looks for late workers

    type :: guest_t
        type(connection_t) :: connection
        type(http_parser_t) :: parser
        logical :: is_used = .false., is_writing = .false., ends = .false.
    end type guest_t

    type, public :: task_server_t
        integer :: port = 0
        type(scheduler_t), private :: scheduler
        type(listener_t), private :: listener
        type(queue_t), private :: queue
        type(guest_t), allocatable, private :: guests(:)
        logical, private :: is_local = .true., is_checked = .false.
    end type task_server_t

contains

    subroutine task_server_open(server, root, status, port, address)
        !! `root` is the folder of the store. Without a port the system chooses
        !! one. Without an address only programs on this computer can connect.
        !! With one, admit the workers before the first wait.
        type(task_server_t), intent(out) :: server
        character(len=*), intent(in) :: root
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: port
        character(len=*), intent(in), optional :: address
        type(status_t) :: closing
        integer :: wanted

        wanted = 0
        if (present(port)) wanted = port
        allocate (server%guests(16))
        call scheduler_open(server%scheduler, root, status)
        if (status%ok()) call queue_open(server%queue, status)
        if (.not. status%ok()) return
        if (present(address)) then
            server%is_local = .false.
            call network_listen(server%listener, wanted, status, address)
        else
            call network_listen(server%listener, wanted, status)
        end if
        if (status%ok()) call queue_accept(server%queue, server%listener, LISTENER_TAG, status)
        server%port = server%listener%port
        if (.not. status%ok()) call task_server_close(server, closing)
    end subroutine task_server_open

    subroutine task_server_admit(server, name, key, status)
        type(task_server_t), intent(inout) :: server
        character(len=*), intent(in) :: name, key
        type(status_t), intent(out) :: status

        call scheduler_admit(server%scheduler, name, key, status)
        if (status%ok()) server%is_checked = .true.
    end subroutine task_server_admit

    subroutine task_server_add(server, task, limits, key, status)
        type(task_server_t), intent(inout) :: server
        type(task_t), intent(in) :: task
        type(task_limits_t), intent(in) :: limits
        character(len=64), intent(out) :: key
        type(status_t), intent(out) :: status

        call scheduler_add(server%scheduler, task, limits, key, status)
    end subroutine task_server_add

    subroutine task_server_wait(server, task, found, status, limit)
        !! The next task that has ended. `found` is false after `limit`
        !! nanoseconds and if no open task is left.
        type(task_server_t), intent(inout) :: server
        type(ended_task_t), intent(out) :: task
        logical, intent(out) :: found
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        type(event_t) :: event
        integer(int64) :: deadline, now, rest

        found = .false.
        if (.not. (server%is_local .or. server%is_checked)) then
            status = status_fail(STD_ERR_ARGUMENT, 'wait for tasks: no worker is admitted, and others could connect')
            return
        end if
        deadline = -1
        if (present(limit)) deadline = time_steady() + max(0_int64, limit)
        do
            call scheduler_expire(server%scheduler, time_steady())
            found = scheduler_next_ended(server%scheduler, task)
            if (found) return
            if (scheduler_open_tasks(server%scheduler) == 0 .and. .not. present(limit)) return
            rest = LOOK_AFTER
            now = time_steady()
            if (deadline >= 0) rest = min(rest, max(0_int64, deadline - now))
            call queue_wait(server%queue, event, status, rest)
            if (.not. status%ok()) return
            if (event%kind == EVENT_NONE) then
                if (deadline >= 0 .and. time_steady() >= deadline) return
            else
                call take_event(server, event)
            end if
        end do
    end subroutine task_server_wait

    subroutine task_server_close(server, status, patience)
        !! Workers that ask within `patience` nanoseconds are told to stop.
        type(task_server_t), intent(inout) :: server
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: patience
        type(event_t) :: event
        integer(int64) :: deadline
        integer :: i

        if (present(patience)) then
            call scheduler_stop(server%scheduler)
            deadline = time_steady() + patience
            do while (time_steady() < deadline .and. (any(server%guests%is_used)))
                call queue_wait(server%queue, event, status, max(0_int64, deadline - time_steady()))
                if (.not. status%ok()) exit
                if (event%kind /= EVENT_NONE) call take_event(server, event)
            end do
        end if
        do i = 1, size(server%guests)
            if (server%guests(i)%is_used) call drop(server, i)
        end do
        call queue_close(server%queue, status)
        call network_close(server%listener, status)
    end subroutine task_server_close

    subroutine take_event(server, event)
        type(task_server_t), intent(inout) :: server
        type(event_t), intent(in) :: event

        select case (event%kind)
        case (EVENT_CONNECTED)
            if (event%status%ok()) call welcome(server, event%connection)
        case (EVENT_DATA)
            call server%guests(event%tag)%parser%add(event%text)
            call serve(server, event%tag)
        case (EVENT_WRITTEN)
            server%guests(event%tag)%is_writing = .false.
            if (server%guests(event%tag)%ends) then
                call drop(server, event%tag)
            else
                call serve(server, event%tag)
            end if
        case (EVENT_CLOSED)
            call drop(server, event%tag)
        end select
    end subroutine take_event

    subroutine welcome(server, connection)
        type(task_server_t), intent(inout) :: server
        type(connection_t), intent(in) :: connection
        type(guest_t), allocatable :: grown(:)
        type(status_t) :: status
        integer :: place

        do place = 1, size(server%guests)
            if (.not. server%guests(place)%is_used) exit
        end do
        if (place > size(server%guests)) then
            allocate (grown(2*size(server%guests)))
            grown(:size(server%guests)) = server%guests
            call move_alloc(grown, server%guests)
        end if
        server%guests(place) = guest_t()
        server%guests(place)%is_used = .true.
        server%guests(place)%connection = connection
        server%guests(place)%parser%most_body = LARGEST_VALUE
        call queue_read(server%queue, connection, place, status)
        if (.not. status%ok()) call drop(server, place)
    end subroutine welcome

    subroutine drop(server, place)
        type(task_server_t), intent(inout) :: server
        integer, intent(in) :: place
        type(status_t) :: status

        call queue_remove(server%queue, place)
        call network_close(server%guests(place)%connection, status)
        server%guests(place) = guest_t()
    end subroutine drop

    subroutine serve(server, place)
        !! Answers the next request, if it is complete and the answer before it
        !! has left.
        type(task_server_t), intent(inout) :: server
        integer, intent(in) :: place
        type(http_message_t) :: request, answer
        character(len=:), allocatable :: text
        integer :: state

        associate (guest => server%guests(place))
            if (guest%is_writing .or. guest%ends) return
            call guest%parser%next(request, state)
            select case (state)
            case (PARSER_HAS_MESSAGE)
                call scheduler_answer(server%scheduler, request, time_steady(), answer)
                answer%is_last = request%is_last
            case (PARSER_REFUSES)
                answer%status = guest%parser%status
                answer%is_last = .true.
            case default
                if (.not. guest%parser%wants_continue) return
                guest%parser%wants_continue = .false.
                call send(server, place, 'HTTP/1.1 100 '//status_phrase(100)//repeat(achar(13)//achar(10), 2))
                return
            end select
            guest%ends = answer%is_last
            call answer_text(answer, text)
        end associate
        call send(server, place, text)
    end subroutine serve

    subroutine send(server, place, text)
        type(task_server_t), intent(inout) :: server
        integer, intent(in) :: place
        character(len=*), intent(in) :: text
        type(status_t) :: status

        server%guests(place)%is_writing = .true.
        call queue_write(server%queue, server%guests(place)%connection, text, place, status)
        if (.not. status%ok()) call drop(server, place)
    end subroutine send

end module fx_task_server
