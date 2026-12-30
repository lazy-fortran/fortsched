module fortsched_scheduler
    !! Hands out tasks to workers and collects their results, by the rules of
    !! doc/TASKS.md. One call answers one request. The caller gives the time, so
    !! nothing here waits. `fortsched_task_server` adds the network.
    !!
    !! The store of fortsched has the values: the files of all tasks have to be in it
    !! before their tasks are added, and the files of the results are in it when
    !! the tasks have ended. Whoever cleans up the store has to keep both.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_map, only: str_map_t
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_IO, STD_ERR_NOT_FOUND
    use fortstd_string, only: starts_with, str, string_list_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_info, file_open, file_read_at, &
        random_name, OPEN_READ
    use fortweb_message, only: http_message_t
    use fortsched_immutable_constants, only: IMMUTABLE_OK
    use fortsched_immutable_manifest, only: IMMUTABLE_BLOB
    use fortsched_store_objects, only: object_check, object_path, object_put_text
    use fortsched_task
    implicit none
    private

    public :: scheduler_open, scheduler_admit, scheduler_add, scheduler_answer, scheduler_expire, &
        scheduler_next_ended, scheduler_stop, scheduler_open_tasks

    integer, parameter, public :: MOST_ATTEMPTS = 3
    integer(int64), parameter :: MICRO = 1000_int64         ! nanoseconds
    integer(int64), parameter :: LEASE = 60000000_int64     ! microseconds, also what a fixed worker gets beside `wall`
    integer(int64), parameter :: ASK_AGAIN = 100000_int64   ! microseconds, if there is no task
    integer(int64), parameter :: REST = 10000000000_int64   ! nanoseconds until a worker gets a task that failed there

    integer, parameter :: WAITING = 1, RUNNING = 2, ENDED = 3

    type, public :: ended_task_t
        character(len=64) :: key = ''
        type(report_t) :: report                ! without ID
        logical :: is_repeatable = .true.       ! no second result with other bytes so far
        integer :: attempts = 0
    end type ended_task_t

    type :: entry_t
        character(len=64) :: key = ''
        character(len=:), allocatable :: text, system
        type(task_limits_t) :: limits
        integer :: state = WAITING, attempts = 0
        character(len=:), allocatable :: failed_at      ! the last worker where it failed
        integer(int64) :: failed = 0
        type(report_t) :: report
        logical :: is_repeatable = .true.
    end type entry_t

    type :: given_t
        !! A claim. Its ID ends with its place in the list.
        integer :: task = 0
        character(len=:), allocatable :: worker
        integer(int64) :: until = 0             ! nanoseconds of the caller's clock
        logical :: is_active = .false.
    end type given_t

    type :: worker_t
        character(len=:), allocatable :: name, key
        integer(int64) :: number = 0            ! of its last request
    end type worker_t

    type, public :: scheduler_t
        private
        character(len=:), allocatable :: root, name
        logical :: is_stopping = .false.
        type(entry_t), allocatable :: tasks(:)
        type(str_map_t) :: places               ! key -> task
        integer, allocatable :: waiting(:), done(:)
        integer :: n_tasks = 0, n_waiting = 0, n_done = 0
        type(given_t), allocatable :: given(:)
        integer :: n_given = 0
        integer, allocatable :: active(:)       ! claims
        integer :: n_active = 0
        type(worker_t), allocatable :: workers(:)
        integer :: n_workers = 0
    end type scheduler_t

contains

    subroutine scheduler_open(s, root, status)
        !! `root` is the folder of the store.
        type(scheduler_t), intent(out) :: s
        character(len=*), intent(in) :: root
        type(status_t), intent(out) :: status

        s%root = root
        ! so that a late report cannot meet a claim of another scheduler
        call random_name(s%name, status)
        allocate (s%tasks(64), s%waiting(64), s%done(64), s%given(64), s%active(64), s%workers(8))
    end subroutine scheduler_open

    subroutine scheduler_admit(s, name, key, status)
        !! From the first admitted worker on, all requests need a check. The key
        !! has 32 random bytes.
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: name, key
        type(status_t), intent(out) :: status
        type(worker_t), allocatable :: grown(:)

        if (.not. is_task_id(name) .or. len(key) /= 32 .or. worker_place(s, name) > 0) then
            status = status_fail(STD_ERR_ARGUMENT, 'admit a worker: a new name of a-z, 0-9 and -, and a key of 32 bytes')
            return
        end if
        if (s%n_workers == size(s%workers)) then
            allocate (grown(2*s%n_workers))
            grown(:s%n_workers) = s%workers
            call move_alloc(grown, s%workers)
        end if
        s%n_workers = s%n_workers + 1
        s%workers(s%n_workers)%name = name
        s%workers(s%n_workers)%key = key
    end subroutine scheduler_admit

    subroutine scheduler_add(s, task, limits, key, status)
        !! The same task again is no second one. If it has a result, this comes
        !! once more. If it ended otherwise, it runs again with these limits.
        type(scheduler_t), intent(inout) :: s
        type(task_t), intent(in) :: task
        type(task_limits_t), intent(in) :: limits
        character(len=64), intent(out) :: key
        type(status_t), intent(out) :: status
        type(entry_t), allocatable :: grown(:)
        character(len=:), allocatable :: text
        integer(int64) :: place
        integer :: i, code

        key = ''
        call task_write(task, text)
        if (len(text) == 0) then
            status = status_fail(STD_ERR_ARGUMENT, 'add a task: the format of tasks cannot hold it')
            return
        end if
        if (min(limits%wall, limits%processor, limits%memory, limits%written) < 0) then
            status = status_fail(STD_ERR_ARGUMENT, 'add a task: negative limit')
            return
        end if
        if (allocated(task%files)) then
            do i = 1, size(task%files)
                if (has_value(s, task%files(i)%content%hash)) cycle
                status = status_fail(STD_ERR_NOT_FOUND, 'add a task: not in the store: '//task%files(i)%path)
                return
            end do
        end if
        key = sha256_string(text)
        if (s%places%get(key, place)) then
            call add_again(s, int(place), limits)
            return
        end if
        call object_put_text(s%root, IMMUTABLE_BLOB, key, text, code)
        if (code /= IMMUTABLE_OK) then
            status = status_fail(STD_ERR_IO, 'add a task: cannot store it')
            return
        end if
        if (s%n_tasks == size(s%tasks)) then
            allocate (grown(2*s%n_tasks))
            grown(:s%n_tasks) = s%tasks
            call move_alloc(grown, s%tasks)
        end if
        s%n_tasks = s%n_tasks + 1
        associate (new => s%tasks(s%n_tasks))
            new%key = key
            new%text = text
            new%system = task%system
            new%limits = limits
            new%failed_at = ''
        end associate
        call s%places%set(key, int(s%n_tasks, int64))
        call append(s%waiting, s%n_waiting, s%n_tasks)
    end subroutine scheduler_add

    subroutine add_again(s, task, limits)
        type(scheduler_t), intent(inout) :: s
        integer, intent(in) :: task
        type(task_limits_t), intent(in) :: limits

        associate (entry => s%tasks(task))
            if (entry%state /= ENDED .or. any(s%done(:s%n_done) == task)) return
            if (entry%report%ended == ENDED_RESULT) then
                call append(s%done, s%n_done, task)
                return
            end if
            entry%state = WAITING
            entry%limits = limits
            entry%attempts = 0
            entry%failed_at = ''
        end associate
        call append(s%waiting, s%n_waiting, task)
    end subroutine add_again

    pure integer function scheduler_open_tasks(s)
        !! Tasks that have not ended.
        type(scheduler_t), intent(in) :: s

        scheduler_open_tasks = count(s%tasks(:s%n_tasks)%state /= ENDED)
    end function scheduler_open_tasks

    subroutine scheduler_stop(s)
        !! Workers that ask for a task or an extension are told to stop.
        type(scheduler_t), intent(inout) :: s

        s%is_stopping = .true.
    end subroutine scheduler_stop

    logical function scheduler_next_ended(s, task) result(found)
        !! Every task comes once, in the order in which they ended.
        type(scheduler_t), intent(inout) :: s
        type(ended_task_t), intent(out) :: task

        found = s%n_done > 0
        if (.not. found) return
        associate (entry => s%tasks(s%done(1)))
            task%key = entry%key
            task%report = entry%report
            task%is_repeatable = entry%is_repeatable
            task%attempts = entry%attempts
        end associate
        call take_out(s%done, s%n_done, 1)
    end function scheduler_next_ended

    ! requests

    subroutine scheduler_answer(s, request, now, answer)
        !! `now` is in nanoseconds of a clock that never goes back.
        type(scheduler_t), intent(inout) :: s
        type(http_message_t), intent(in) :: request
        integer(int64), intent(in) :: now
        type(http_message_t), intent(out) :: answer
        character(len=:), allocatable :: name
        character(len=64) :: check
        integer :: worker

        call scheduler_expire(s, now)
        answer%body = ''
        name = request%header('fortsched-worker')
        worker = 0
        if (s%n_workers > 0) then
            call check_request(s, request, name, worker, check)
            if (worker == 0) then
                answer%status = 401
                return
            end if
        end if
        call find_answer(s, request, name, now, answer)
        if (worker > 0 .and. .not. (request%method == 'GET' .and. starts_with(request%target, '/value/'))) &
            call answer%set('Fortsched-Check', reply_check(s%workers(worker)%key, check, answer%status, answer%body))
    end subroutine scheduler_answer

    subroutine check_request(s, request, name, worker, check)
        type(scheduler_t), intent(inout) :: s
        type(http_message_t), intent(in) :: request
        character(len=*), intent(in) :: name
        integer, intent(out) :: worker
        character(len=64), intent(out) :: check
        character(len=:), allocatable :: text
        integer(int64) :: number
        integer :: i, different, iostat

        check = ''
        worker = 0
        text = request%header('fortsched-number')
        if (len(text) < 1 .or. len(text) > 19 .or. verify(text, '0123456789') > 0) return
        read (text, *, iostat=iostat) number
        if (iostat /= 0) return
        i = worker_place(s, name)
        if (i == 0) return
        if (number <= s%workers(i)%number) return
        check = request_check(s%workers(i)%key, request%method//' '//request%target, name, number, request%body)
        text = request%header('fortsched-check')
        if (len(text) /= 64) return
        ! always all digits, so that the time tells nothing about them
        different = 0
        do worker = 1, 64
            different = ior(different, ieor(ichar(check(worker:worker)), ichar(text(worker:worker))))
        end do
        worker = 0
        if (different /= 0) return
        s%workers(i)%number = number
        worker = i
    end subroutine check_request

    subroutine find_answer(s, request, worker, now, answer)
        type(scheduler_t), intent(inout) :: s
        type(http_message_t), intent(in) :: request
        character(len=*), intent(in) :: worker
        integer(int64), intent(in) :: now
        type(http_message_t), intent(inout) :: answer

        answer%status = 400
        select case (request%method)
        case ('GET')
            if (starts_with(request%target, '/value/')) call give_value(s, request, answer)
        case ('PUT')
            if (starts_with(request%target, '/value/')) call take_value(s, request, answer)
        case ('POST')
            if (request%target == '/claim') then
                call give_task(s, request%body, worker, now, answer)
            else if (request%target == '/result') then
                call take_report(s, request%body, now, answer)
            else if (request%target == '/missing') then
                call name_missing(s, request%body, answer)
            else if (starts_with(request%target, '/claim/')) then
                call extend(s, request%target(8:), now, answer)
            end if
        end select
    end subroutine find_answer

    ! values

    logical function has_value(s, hash)
        type(scheduler_t), intent(in) :: s
        character(len=*), intent(in) :: hash
        integer :: code

        call object_check(s%root, IMMUTABLE_BLOB, hash, code)
        has_value = code == IMMUTABLE_OK
    end function has_value

    subroutine give_value(s, request, answer)
        !! The worker compares the hash of what it gets, so it is not done here.
        type(scheduler_t), intent(in) :: s
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(inout) :: answer
        character(len=:), allocatable :: range
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status, closed
        integer(int64) :: first, last, got

        answer%status = 404
        associate (hash => request%target(8:))
            if (.not. is_hash(hash)) return
            call file_open(file, object_path(s%root, IMMUTABLE_BLOB, hash), OPEN_READ, status, follow=.false.)
        end associate
        if (.not. status%ok()) return
        call file_info(file, info, status)
        if (status%ok()) then
            first = 0
            last = info%size - 1
            answer%status = 200
            range = request%header('range')
            if (len(range) > 0) call read_range(range, info%size, first, last, answer%status)
            if (answer%status == 206) call answer%set('Content-Range', &
                'bytes '//str(first)//'-'//str(last)//'/'//str(info%size))
            if (answer%status < 300 .and. last >= first) then
                deallocate (answer%body)
                allocate (character(len=last - first + 1) :: answer%body)
                call file_read_at(file, first, answer%body, last - first + 1, got, status)
                if (.not. status%ok() .or. got /= last - first + 1) then
                    answer%status = 500
                    answer%body = ''
                end if
            end if
        end if
        call file_close(file, closed)
    end subroutine give_value

    subroutine read_range(text, size, first, last, code)
        !! bytes=A-B or bytes=A-. Any other form may be ignored, says RFC 9110.
        character(len=*), intent(in) :: text
        integer(int64), intent(in) :: size
        integer(int64), intent(inout) :: first, last
        integer, intent(inout) :: code
        integer(int64) :: a, b
        integer :: dash, iostat

        if (.not. starts_with(text, 'bytes=')) return
        dash = index(text, '-')
        if (dash < 8 .or. verify(text(7:), '0123456789-') > 0 .or. len(text) > 45) return
        read (text(7:dash - 1), *, iostat=iostat) a
        if (iostat /= 0) return
        b = size - 1
        if (dash < len(text)) then
            read (text(dash + 1:), *, iostat=iostat) b
            if (iostat /= 0 .or. b < a) return
        end if
        code = 416
        if (a >= size) return
        first = a
        last = min(b, size - 1)
        code = 206
    end subroutine read_range

    subroutine take_value(s, request, answer)
        type(scheduler_t), intent(in) :: s
        type(http_message_t), intent(in) :: request
        type(http_message_t), intent(inout) :: answer
        integer :: code

        associate (hash => request%target(8:))
            if (.not. is_hash(hash)) return
            if (sha256_string(request%body) /= hash) return
            answer%status = 200
            if (has_value(s, hash)) return
            call object_put_text(s%root, IMMUTABLE_BLOB, hash, request%body, code)
            if (code /= IMMUTABLE_OK) answer%status = 500
        end associate
    end subroutine take_value

    subroutine name_missing(s, body, answer)
        type(scheduler_t), intent(in) :: s
        character(len=*), intent(in) :: body
        type(http_message_t), intent(inout) :: answer
        type(string_list_t) :: list, missing
        logical :: ok
        integer :: i

        call hash_list_read(body, list, ok)
        if (.not. ok) return
        do i = 1, list%n
            if (.not. has_value(s, list%items(i)%s)) call missing%push(list%items(i)%s)
        end do
        call hash_list_write(missing, answer%body)
        answer%status = 200
    end subroutine name_missing

    ! claims

    subroutine give_task(s, body, worker, now, answer)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: body, worker
        integer(int64), intent(in) :: now
        type(http_message_t), intent(inout) :: answer
        type(given_t), allocatable :: grown(:)
        type(wish_t) :: wish
        type(claim_t) :: claim
        integer :: i, task
        logical :: ok

        call wish_read(body, wish, ok)
        if (.not. ok) return
        answer%status = 200
        task = 0
        if (.not. s%is_stopping) then
            do i = 1, s%n_waiting
                if (.not. suits(s%tasks(s%waiting(i)), wish, worker, now)) cycle
                task = s%waiting(i)
                call take_out(s%waiting, s%n_waiting, i)
                exit
            end do
        end if
        if (task == 0) then
            claim%kind = merge(CLAIM_STOP, CLAIM_WAIT, s%is_stopping)
            claim%wait = ASK_AGAIN
            call claim_write(claim, answer%body)
            return
        end if
        if (s%n_given == size(s%given)) then
            allocate (grown(2*s%n_given))
            grown(:s%n_given) = s%given
            call move_alloc(grown, s%given)
        end if
        s%n_given = s%n_given + 1
        associate (entry => s%tasks(task), given => s%given(s%n_given))
            entry%state = RUNNING
            entry%attempts = entry%attempts + 1
            claim%kind = CLAIM_TASK
            claim%id = s%name//'-'//str(s%n_given)
            claim%lease = LEASE
            if (wish%is_fixed) claim%lease = entry%limits%wall + LEASE
            claim%limits = entry%limits
            claim%task = entry%text
            given%task = task
            given%worker = worker
            given%until = now + MICRO*claim%lease
            given%is_active = .true.
        end associate
        call append(s%active, s%n_active, s%n_given)
        call claim_write(claim, answer%body)
    end subroutine give_task

    pure logical function suits(entry, wish, worker, now)
        type(entry_t), intent(in) :: entry
        type(wish_t), intent(in) :: wish
        character(len=*), intent(in) :: worker
        integer(int64), intent(in) :: now
        integer :: i

        suits = .false.
        do i = 1, wish%systems%n
            if (wish%systems%items(i)%s == entry%system) suits = .true.
        end do
        if (entry%limits%memory > wish%memory) suits = .false.
        if (wish%is_fixed .and. entry%limits%wall == 0) suits = .false.
        ! others first
        if (entry%attempts > 0 .and. entry%failed_at == worker .and. now < entry%failed + REST) suits = .false.
    end function suits

    integer function claim_place(s, id) result(place)
        !! 0 for an ID that this scheduler has not given.
        type(scheduler_t), intent(in) :: s
        character(len=*), intent(in) :: id
        integer :: iostat

        place = 0
        if (.not. starts_with(id, s%name//'-') .or. len(id) > len(s%name) + 10) return
        associate (digits => id(len(s%name) + 2:))
            if (len(digits) == 0 .or. verify(digits, '0123456789') > 0) return
            read (digits, *, iostat=iostat) place
            if (iostat /= 0 .or. place > s%n_given .or. place < 1) place = 0
        end associate
    end function claim_place

    subroutine extend(s, id, now, answer)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: id
        integer(int64), intent(in) :: now
        type(http_message_t), intent(inout) :: answer
        integer :: place

        answer%status = 404
        place = claim_place(s, id)
        if (place == 0) return
        answer%status = 200
        associate (given => s%given(place))
            if (given%is_active .and. .not. s%is_stopping) then
                given%until = now + MICRO*LEASE
                call lease_write(LEASE, answer%body)
            else
                call lease_write(-1_int64, answer%body)
            end if
        end associate
    end subroutine extend

    subroutine scheduler_expire(s, now)
        !! Takes tasks back from workers that have not been heard of in time.
        type(scheduler_t), intent(inout) :: s
        integer(int64), intent(in) :: now
        type(report_t) :: report
        integer :: i, place

        do i = s%n_active, 1, -1
            place = s%active(i)
            if (now <= s%given(place)%until) cycle
            report%ended = ENDED_FAILURE
            report%text = 'the worker has not answered in time'
            call end_claim(s, place)
            call fail(s, place, report, now)
        end do
    end subroutine scheduler_expire

    subroutine end_claim(s, place)
        type(scheduler_t), intent(inout) :: s
        integer, intent(in) :: place
        integer :: i

        s%given(place)%is_active = .false.
        do i = 1, s%n_active
            if (s%active(i) /= place) cycle
            call take_out(s%active, s%n_active, i)
            return
        end do
    end subroutine end_claim

    ! reports

    subroutine take_report(s, body, now, answer)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: body
        integer(int64), intent(in) :: now
        type(http_message_t), intent(inout) :: answer
        type(report_t) :: report
        integer :: place, task, i
        logical :: ok, was_active

        call report_read(body, report, ok)
        if (.not. ok) return
        place = claim_place(s, report%id)
        if (place == 0) then
            answer%status = 404
            return
        end if
        task = s%given(place)%task
        if (report%ended == ENDED_RESULT) then
            if (.not. is_complete(s, report%text, s%tasks(task)%key)) return
        end if
        answer%status = 200
        answer%body = 'ok'//achar(10)
        was_active = s%given(place)%is_active
        call end_claim(s, place)
        select case (report%ended)
        case (ENDED_RESULT)
            associate (entry => s%tasks(task))
                if (entry%state == ENDED .and. entry%report%ended == ENDED_RESULT) then
                    if (entry%report%text /= report%text) entry%is_repeatable = .false.
                    return
                end if
                if (entry%state == ENDED) return
            end associate
            ! it may have been given to another worker meanwhile, or wait again
            do i = 1, s%n_waiting
                if (s%waiting(i) /= task) cycle
                call take_out(s%waiting, s%n_waiting, i)
                exit
            end do
            do i = s%n_active, 1, -1
                if (s%given(s%active(i))%task == task) call end_claim(s, s%active(i))
            end do
            call finish(s, task, report)
        case (ENDED_LIMIT)
            if (was_active) call finish(s, task, report)
        case (ENDED_FAILURE)
            if (was_active) call fail(s, place, report, now)
        end select
    end subroutine take_report

    logical function is_complete(s, text, key)
        !! A result of this task whose values have all arrived.
        type(scheduler_t), intent(in) :: s
        character(len=*), intent(in) :: text, key
        type(task_result_t) :: result
        integer :: i

        call result_read(text, result, is_complete)
        if (is_complete) is_complete = result%task == key
        if (is_complete) is_complete = has_value(s, result%output%hash) .and. has_value(s, result%error%hash)
        if (.not. is_complete) return
        do i = 1, size(result%files)
            is_complete = is_complete .and. has_value(s, result%files(i)%content%hash)
        end do
    end function is_complete

    subroutine finish(s, task, report)
        type(scheduler_t), intent(inout) :: s
        integer, intent(in) :: task
        type(report_t), intent(in) :: report

        s%tasks(task)%state = ENDED
        s%tasks(task)%report = report
        s%tasks(task)%report%id = ''
        call append(s%done, s%n_done, task)
    end subroutine finish

    subroutine fail(s, place, report, now)
        type(scheduler_t), intent(inout) :: s
        integer, intent(in) :: place
        type(report_t), intent(in) :: report
        integer(int64), intent(in) :: now

        associate (given => s%given(place))
            if (s%tasks(given%task)%attempts >= MOST_ATTEMPTS) then
                call finish(s, given%task, report)
                return
            end if
            s%tasks(given%task)%state = WAITING
            s%tasks(given%task)%failed_at = given%worker
            s%tasks(given%task)%failed = now
            call append(s%waiting, s%n_waiting, given%task)
        end associate
    end subroutine fail

    ! lists

    pure integer function worker_place(s, name)
        type(scheduler_t), intent(in) :: s
        character(len=*), intent(in) :: name

        do worker_place = s%n_workers, 1, -1
            if (s%workers(worker_place)%name == name .and. len(s%workers(worker_place)%name) == len(name)) return
        end do
    end function worker_place

    pure subroutine append(list, n, item)
        integer, allocatable, intent(inout) :: list(:)
        integer, intent(inout) :: n
        integer, intent(in) :: item

        if (n == size(list)) list = [list, list]
        n = n + 1
        list(n) = item
    end subroutine append

    pure subroutine take_out(list, n, place)
        integer, intent(inout) :: list(:)
        integer, intent(inout) :: n
        integer, intent(in) :: place

        list(place:n - 1) = list(place + 1:n)
        n = n - 1
    end subroutine take_out

end module fortsched_scheduler
