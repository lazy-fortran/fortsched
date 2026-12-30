module fortsched_task_server
    !! A scheduler with its workers on the network. The program that has the
    !! tasks runs it itself: it adds tasks and calls `task_server_wait`, which
    !! serves all connections until a task has ended.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT
    use fortstd_system, only: time_steady
    use fortweb_message, only: http_message_t
    use fortweb_server, only: web_answer, web_close, web_event_t, web_guests, web_open, web_server_t, &
        web_wait, WEB_REQUEST
    use fortsched_scheduler
    use fortsched_task, only: task_limits_t, task_t
    implicit none
    private

    public :: task_server_open, task_server_admit, task_server_add, task_server_wait, task_server_close
    public :: ended_task_t, task_limits_t, task_t

    integer(int64), parameter :: LARGEST_VALUE = 1073741824_int64
    integer(int64), parameter :: LOOK_AFTER = 1000000000_int64      ! nanoseconds between looks for late workers

    type, public :: task_server_t
        integer :: port = 0
        type(scheduler_t), private :: scheduler
        type(web_server_t), private :: web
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

        server%is_local = .not. present(address)
        call scheduler_open(server%scheduler, root, status)
        if (status%ok()) call web_open(server%web, status, port, address)
        server%port = server%web%port
        server%web%most_body = LARGEST_VALUE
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
        integer(int64) :: deadline, rest
        logical :: served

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
            if (deadline >= 0) rest = min(rest, max(0_int64, deadline - time_steady()))
            call serve(server, rest, served, status)
            if (.not. status%ok()) return
            if (.not. served .and. deadline >= 0 .and. time_steady() >= deadline) return
        end do
    end subroutine task_server_wait

    subroutine task_server_close(server, status, patience)
        !! Workers that ask within `patience` nanoseconds are told to stop.
        type(task_server_t), intent(inout) :: server
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: patience
        integer(int64) :: deadline
        logical :: served

        if (present(patience)) then
            call scheduler_stop(server%scheduler)
            deadline = time_steady() + patience
            do while (time_steady() < deadline .and. web_guests(server%web) > 0)
                call serve(server, max(0_int64, deadline - time_steady()), served, status)
                if (.not. status%ok()) exit
            end do
        end if
        call web_close(server%web)
    end subroutine task_server_close

    subroutine serve(server, limit, served, status)
        !! Answers the next request, if one comes within `limit` nanoseconds.
        type(task_server_t), intent(inout) :: server
        integer(int64), intent(in) :: limit
        logical, intent(out) :: served
        type(status_t), intent(out) :: status
        type(web_event_t) :: event
        type(http_message_t) :: answer

        call web_wait(server%web, event, status, limit)
        served = event%kind == WEB_REQUEST
        if (.not. served) return
        call scheduler_answer(server%scheduler, event%request, time_steady(), answer)
        call web_answer(server%web, event%guest, answer)
    end subroutine serve

end module fortsched_task_server
