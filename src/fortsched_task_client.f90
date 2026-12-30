module fortsched_task_client
    !! The requests of a worker by doc/TASKS.md: one connection that is opened
    !! again when it breaks, repeated requests, and the check of messages.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_IO, &
        STD_ERR_NOT_FOUND
    use fortstd_string, only: starts_with, str
    use fortstd_system, only: time_now, time_sleep, time_steady
    use fortweb_client, only: web_client_t, web_client_open => client_open, web_client_ask => client_ask, &
        web_client_close => client_close
    use fortweb_message, only: http_message_t
    use fortsched_task, only: is_task_id, reply_check, request_check
    implicit none
    private

    public :: client_open, client_ask, client_value, client_close

    integer(int64), parameter :: SECOND = 1000000000_int64
    integer(int64), parameter, public :: LARGEST_PART = 67108864_int64      ! bytes of a value in one answer

    type, public :: task_client_t
        character(len=:), allocatable, private :: name, key
        integer(int64), private :: number = 0
        type(web_client_t), private :: web
    end type task_client_t

contains

    subroutine client_open(client, host, port, status, name, key)
        !! Connects with the first request. `name` and `key` are those that the
        !! scheduler admits.
        type(task_client_t), intent(out) :: client
        character(len=*), intent(in) :: host
        integer, intent(in) :: port
        type(status_t), intent(out) :: status
        character(len=*), intent(in), optional :: name, key

        call web_client_open(client%web, host, port)
        client%web%most_body = LARGEST_PART
        client%name = ''
        client%key = ''
        if (.not. present(key)) return
        client%key = key
        if (present(name)) client%name = name
        if (len(key) /= 32 .or. .not. is_task_id(client%name)) &
            status = status_fail(STD_ERR_ARGUMENT, 'a worker with a key needs a name and 32 bytes of key')
    end subroutine client_open

    subroutine client_ask(client, action, body, answer, status, limit)
        !! `action` is the method, a space and the path. Repeats the request for
        !! at most `limit` nanoseconds. STD_ERR_NOT_FOUND for an unknown claim or
        !! value, STD_ERR_DENIED if one side does not accept the key of the other.
        type(task_client_t), intent(inout) :: client
        character(len=*), intent(in) :: action, body
        character(len=:), allocatable, intent(out) :: answer
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: limit
        type(http_message_t) :: reply

        call ask(client, action, body, '', reply, status, limit)
        call move_alloc(reply%body, answer)
    end subroutine client_ask

    subroutine client_value(client, hash, first, last, value, status, limit)
        !! The bytes `first` to `last` of a value, counted from 0. The caller
        !! compares the hash once it has all.
        type(task_client_t), intent(inout) :: client
        character(len=64), intent(in) :: hash
        integer(int64), intent(in) :: first, last
        character(len=:), allocatable, intent(out) :: value
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: limit
        type(http_message_t) :: reply

        call ask(client, 'GET /value/'//hash, '', 'bytes='//str(first)//'-'//str(last), reply, status, limit)
        call move_alloc(reply%body, value)
        if (.not. status%ok()) return
        if (len(value, int64) /= last - first + 1) &
            status = status_fail(STD_ERR_IO, 'value '//hash//' has another size')
    end subroutine client_value

    subroutine client_close(client)
        type(task_client_t), intent(inout) :: client

        call web_client_close(client%web)
    end subroutine client_close

    subroutine ask(client, action, body, range, reply, status, limit)
        type(task_client_t), intent(inout) :: client
        character(len=*), intent(in) :: action, body, range
        type(http_message_t), intent(out) :: reply
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: limit
        integer(int64) :: deadline, pause
        logical :: was_open

        deadline = time_steady() + limit
        pause = SECOND
        do
            was_open = client%web%is_open
            call try(client, action, body, range, reply, status, deadline)
            if (.not. status%ok()) call client_close(client)
            if (status%ok() .and. reply%status < 500) exit
            ! the other side may close a connection that rests, without a reason to wait
            if (was_open .and. .not. status%ok()) cycle
            if (status%ok()) status = status_fail(STD_ERR_IO, action//': the scheduler answers '//str(reply%status))
            if (status%code == STD_ERR_DENIED .or. time_steady() + pause >= deadline) return
            call time_sleep(pause)
            pause = min(2*pause, 60*SECOND)
        end do
        select case (reply%status)
        case (200, 206)
        case (401)
            status = status_fail(STD_ERR_DENIED, action//': the scheduler does not accept this worker')
        case (404)
            status = status_fail(STD_ERR_NOT_FOUND, action//': unknown to the scheduler')
        case default
            status = status_fail(STD_ERR_ARGUMENT, action//': the scheduler answers '//str(reply%status))
        end select
    end subroutine ask

    subroutine try(client, action, body, range, reply, status, deadline)
        type(task_client_t), intent(inout) :: client
        character(len=*), intent(in) :: action, body, range
        type(http_message_t), intent(out) :: reply
        type(status_t), intent(out) :: status
        integer(int64), intent(in) :: deadline
        type(http_message_t) :: request
        character(len=64) :: check
        integer :: space

        space = index(action, ' ')
        request%method = action(:space - 1)
        request%target = action(space + 1:)
        request%body = body
        if (range /= '') call request%set('Range', range)
        if (len(client%key) > 0) then
            ! also greater than in an earlier run of this worker
            client%number = max(client%number + 1, time_now())
            check = request_check(client%key, action, client%name, client%number, body)
            call request%set('Fortsched-Worker', client%name)
            call request%set('Fortsched-Number', str(client%number))
            call request%set('Fortsched-Check', check)
        end if
        call web_client_ask(client%web, request, reply, status, max(0_int64, deadline - time_steady()))
        if (.not. allocated(reply%body)) reply%body = ''
        if (.not. status%ok()) return
        ! the hash covers a value, and nobody without the key can say 401 about anything else
        if (len(client%key) == 0 .or. starts_with(action, 'GET ') .or. reply%status == 401) return
        if (reply%header('fortsched-check') /= reply_check(client%key, check, reply%status, reply%body)) &
            status = status_fail(STD_ERR_DENIED, action//': the answer has a wrong check')
    end subroutine try

end module fortsched_task_client
