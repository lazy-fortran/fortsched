module fortsched_worker
    !! Takes tasks from a scheduler, runs them one after another and sends their
    !! results, by doc/TASKS.md. Several workers of one computer may use the
    !! same folder. It keeps the files of tasks for the next ones.
    !!
    !!     <folder>/store          files by hash
    !!     <folder>/jobs/<name>    one worker: `lock` while it lives, `root` of its job
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_DENIED, STD_ERR_NOT_FOUND, &
        STD_ERR_UNSUPPORTED
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortsched_immutable_constants, only: IMMUTABLE_CORRUPT, IMMUTABLE_MISSING, IMMUTABLE_OK
    use fortsched_immutable_manifest, only: IMMUTABLE_BLOB
    use fortsched_immutable_store, only: immutable_store_init, immutable_store_t
    use fortsched_job
    use fortsched_store_evict, only: evict_limits_t, evict_stats_t, store_evict, store_evict_due
    use fortsched_store_files, only: store_folder, store_lock, store_unlock
    use fortsched_store_objects, only: object_put_file, object_put_text, object_renew
    use fortsched_task
    use fortsched_task_client
    implicit none
    private

    public :: worker_run, worker_systems

    integer(int64), parameter :: MICRO = 1000_int64, SECOND = 1000000000_int64
    integer(int64), parameter :: WHILE_RUNNING = 5*SECOND       ! for one extension, since limits wait meanwhile
    integer(int64), parameter :: HOUR = 3600_int64

    type, public :: worker_options_t
        character(len=:), allocatable :: folder
        character(len=:), allocatable :: name, key      ! as the scheduler admits them. Without a key there is no check
        type(string_list_t) :: systems                  ! empty: `worker_systems`
        integer(int64) :: memory = 0                    ! bytes for one job, 0: what is free at the start
        integer(int64) :: patience = 600*SECOND         ! nanoseconds without an answer of the scheduler
        integer(int64) :: most_stored = 20000000000_int64   ! bytes, then files of the last day stay
    end type worker_options_t

    type :: worker_t
        type(task_client_t) :: client
        type(worker_options_t) :: options
        character(len=:), allocatable :: store, place, root
        type(file_t) :: lock
        ! the present claim
        type(claim_t) :: claim
        integer(int64) :: ends = 0, ask_at = 0          ! of its lease
        logical :: is_lost = .false.
    end type worker_t

contains

    subroutine worker_run(host, port, options, status, n_tasks)
        !! Returns when the scheduler says stop, which is a good status, or has
        !! not answered for too long.
        character(len=*), intent(in) :: host
        integer, intent(in) :: port
        type(worker_options_t), intent(in) :: options
        type(status_t), intent(out) :: status
        integer, intent(out), optional :: n_tasks
        type(worker_t) :: worker
        type(status_t) :: closing
        integer :: n

        n = 0
        if (.not. system_can(CAN_CONFINE)) then
            status = status_fail(STD_ERR_UNSUPPORTED, 'worker: this system cannot give a program a root of its own')
            return
        end if
        worker%options = options
        if (worker%options%systems%n == 0) call worker_systems(worker%options%systems)
        if (worker%options%memory == 0) worker%options%memory = system_memory_free()
        if (allocated(options%key)) then
            call client_open(worker%client, host, port, status, options%name, options%key)
        else
            call client_open(worker%client, host, port, status)
        end if
        if (status%ok()) call take_place(worker, status)
        if (.not. status%ok()) return
        do
            call next_claim(worker, status)
            if (.not. status%ok() .or. worker%claim%kind == CLAIM_STOP) exit
            call perform(worker, status)
            if (.not. status%ok()) exit
            n = n + 1
        end do
        if (present(n_tasks)) n_tasks = n
        call client_close(worker%client)
        call store_unlock(worker%lock, closing)
        call folder_remove_tree(worker%place, closing)
    end subroutine worker_run

    subroutine worker_systems(systems)
        !! Those of version 1 that this computer has.
        type(string_list_t), intent(out) :: systems
        character(len=:), allocatable :: processor
        type(status_t) :: status
        integer :: n

        if (system_name() /= 'linux') return
        call file_read_all('/proc/sys/kernel/arch', processor, status)
        if (.not. status%ok()) return
        n = index(processor, achar(10)) - 1
        if (n > 0) call systems%push(processor(:n)//'-linux')
    end subroutine worker_systems

    subroutine take_place(worker, status)
        !! A folder for this worker. Those of workers that have crashed go.
        type(worker_t), intent(inout) :: worker
        type(status_t), intent(out) :: status
        type(immutable_store_t) :: store
        type(file_t) :: all, other
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        character(len=:), allocatable :: jobs, name, whole
        type(status_t) :: removing
        integer :: i, code

        call store_folder(worker%options%folder, status)
        if (status%ok()) call name_resolve(worker%options%folder, whole, status)
        if (.not. status%ok()) return
        worker%store = whole//'/store'
        call immutable_store_init(store, worker%store, code)
        if (code /= IMMUTABLE_OK) status = status_fail(STD_ERR_ARGUMENT, 'worker: no store in '//whole)
        jobs = whole//'/jobs'
        if (status%ok()) call store_folder(jobs, status)
        if (status%ok()) call random_name(name, status)
        if (.not. status%ok()) return
        call store_lock(whole//'/lock', all, status, wait=.true.)
        if (.not. status%ok()) return
        call folder_list(jobs, names, kinds, status)
        do i = 1, names%n
            call store_lock(jobs//'/'//names%items(i)%s//'/lock', other, removing, wait=.false.)
            if (.not. (removing%ok() .or. removing%code == STD_ERR_NOT_FOUND)) cycle
            if (removing%ok()) call store_unlock(other, removing)
            call folder_remove_tree(jobs//'/'//names%items(i)%s, removing)
        end do
        worker%place = jobs//'/'//name
        worker%root = worker%place//'/root'
        call folder_create(worker%place, status, permissions=int(o'700'))
        if (status%ok()) call store_lock(worker%place//'/lock', worker%lock, status, wait=.false.)
        call store_unlock(all, removing)
    end subroutine take_place

    subroutine next_claim(worker, status)
        !! CLAIM_TASK or CLAIM_STOP.
        type(worker_t), intent(inout) :: worker
        type(status_t), intent(out) :: status
        type(wish_t) :: wish
        character(len=:), allocatable :: text, answer
        integer(int64) :: received
        logical :: ok

        wish%systems = worker%options%systems
        wish%memory = worker%options%memory
        call wish_write(wish, text)
        do
            call client_ask(worker%client, 'POST /claim', text, answer, status, worker%options%patience)
            if (.not. status%ok()) return
            received = time_steady()
            call claim_read(answer, worker%claim, ok)
            if (.not. ok) then
                status = status_fail(STD_ERR_ARGUMENT, 'worker: the scheduler answers in another format')
                return
            end if
            if (worker%claim%kind /= CLAIM_WAIT) exit
            call clean(worker)
            call time_sleep(min(worker%claim%wait, 60000000_int64)*MICRO)
        end do
        worker%is_lost = .false.
        call note_lease(worker, received, worker%claim%lease)
    end subroutine next_claim

    subroutine clean(worker)
        type(worker_t), intent(in) :: worker
        type(evict_stats_t) :: stats
        logical :: due
        integer :: code

        call store_evict_due(worker%store, HOUR, due)
        if (due) call store_evict(worker%store, evict_limits_t(most=worker%options%most_stored, &
            aim=worker%options%most_stored/2, grace=24*HOUR, leftover_age=24*HOUR), stats, code)
    end subroutine clean

    ! the claim

    subroutine note_lease(worker, received, lease)
        type(worker_t), intent(inout) :: worker
        integer(int64), intent(in) :: received, lease

        worker%ends = received + min(lease, huge(lease)/(4*MICRO))*MICRO
        worker%ask_at = received + (worker%ends - received)/2
    end subroutine note_lease

    subroutine keep_claim(worker)
        !! Extends the claim once half of its time is over.
        type(worker_t), intent(inout) :: worker
        character(len=:), allocatable :: answer
        type(status_t) :: status
        integer(int64) :: lease, received
        logical :: ok

        if (worker%is_lost .or. time_steady() < worker%ask_at) return
        call client_ask(worker%client, 'POST /claim/'//worker%claim%id, '', answer, status, &
            max(0_int64, min(WHILE_RUNNING, worker%ends - time_steady())))
        received = time_steady()
        if (status%ok()) then
            call lease_read(answer, lease, ok)
            if (ok .and. lease >= 0) then
                call note_lease(worker, received, lease)
                return
            end if
            worker%is_lost = .true.
        else
            worker%is_lost = status%code == STD_ERR_NOT_FOUND .or. status%code == STD_ERR_DENIED .or. &
                received >= worker%ends
            worker%ask_at = received + SECOND
        end if
    end subroutine keep_claim

    ! one task

    subroutine perform(worker, status)
        !! A bad status is one of the connection or of this computer. Whatever is
        !! wrong with the task goes into the report.
        type(worker_t), intent(inout) :: worker
        type(status_t), intent(out) :: status
        type(task_t) :: task
        type(report_t) :: report
        type(status_t) :: removing
        character(len=:), allocatable :: text, answer, failure

        report%id = worker%claim%id
        call read_task(worker, task, failure)
        if (.not. allocated(failure)) call prepare(worker, task, failure)
        if (.not. (allocated(failure) .or. worker%is_lost)) call run(worker, task, report, failure)
        call folder_remove_tree(worker%root, removing)
        if (worker%is_lost) return
        if (allocated(failure)) then
            report%ended = ENDED_FAILURE
            report%text = failure
        end if
        call report_write(report, text)
        call client_ask(worker%client, 'POST /result', text, answer, status, worker%options%patience)
        ! refused by an unknown claim: another worker has the task by now
        if (status%code == STD_ERR_NOT_FOUND) status = status_t()
        if (status%ok() .and. .not. removing%ok()) status = removing
    end subroutine perform

    subroutine read_task(worker, task, failure)
        type(worker_t), intent(in) :: worker
        type(task_t), intent(out) :: task
        character(len=:), allocatable, intent(out) :: failure
        logical :: ok

        if (sha256_string(worker%claim%task) /= worker%claim%key) then
            failure = 'the task has another hash than its key'
            return
        end if
        call task_read(worker%claim%task, task, ok)
        if (.not. ok) then
            failure = 'the task has a wrong format'
        else if (.not. worker%options%systems%has(task%system)) then
            failure = 'this worker has not the system '//task%system
        end if
    end subroutine read_task

    subroutine prepare(worker, task, failure)
        type(worker_t), intent(inout) :: worker
        type(task_t), intent(in) :: task
        character(len=:), allocatable, intent(out) :: failure
        type(status_t) :: status
        integer :: i, code

        call folder_create(worker%root, status)
        do i = 1, size(task%files)
            if (.not. status%ok()) exit
            associate (file => task%files(i))
                call job_place(worker%root, worker%store, file, code)
                if (code == IMMUTABLE_MISSING .or. code == IMMUTABLE_CORRUPT) then
                    call fetch(worker, file%content, status)
                    if (worker%is_lost .or. .not. status%ok()) exit
                    call job_place(worker%root, worker%store, file, code)
                else
                    call object_renew(worker%store, IMMUTABLE_BLOB, file%content%hash, code)
                end if
                if (code /= IMMUTABLE_OK) then
                    failure = 'cannot make the file '//file%path
                    return
                end if
            end associate
            call keep_claim(worker)
            if (worker%is_lost) return
        end do
        if (status%ok()) call job_settle(worker%root, task%folder, status)
        if (.not. status%ok()) failure = status%message
    end subroutine prepare

    subroutine fetch(worker, content, status)
        !! Gets a value in parts. The store takes it only with the right hash.
        type(worker_t), intent(inout) :: worker
        type(content_t), intent(in) :: content
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: part
        type(file_t) :: file
        type(status_t) :: closing
        integer(int64) :: first, last
        integer :: code

        if (content%size <= LARGEST_PART) then
            part = ''
            if (content%size > 0) call client_value(worker%client, content%hash, 0_int64, content%size - 1, part, &
                status, worker%options%patience)
            if (.not. status%ok()) return
            if (sha256_string(part) == content%hash) then
                call object_put_text(worker%store, IMMUTABLE_BLOB, content%hash, part, code)
                if (code == IMMUTABLE_OK) return
            end if
        else
            call file_open(file, worker%place//'/value', OPEN_READ_WRITE, status, CREATE_OR_EMPTY)
            first = 0
            do while (status%ok() .and. first < content%size)
                last = min(first + LARGEST_PART, content%size) - 1
                call client_value(worker%client, content%hash, first, last, part, status, worker%options%patience)
                if (status%ok()) call file_write_at(file, first, part, len(part, int64), status)
                first = last + 1
                call keep_claim(worker)
                if (worker%is_lost) exit
            end do
            code = -1
            if (status%ok() .and. .not. worker%is_lost) &
                call object_put_file(worker%store, content%hash, file, code)
            call file_close(file, closing)
            call file_remove(worker%place//'/value', closing)
            if (code == IMMUTABLE_OK .or. worker%is_lost .or. .not. status%ok()) return
        end if
        status = status_fail(STD_ERR_ARGUMENT, 'the value '//content%hash//' arrived with other bytes or cannot be stored')
    end subroutine fetch

    subroutine run(worker, task, report, failure)
        type(worker_t), intent(inout) :: worker
        type(task_t), intent(in) :: task
        type(report_t), intent(inout) :: report
        character(len=:), allocatable, intent(out) :: failure
        type(running_job_t) :: job
        type(task_result_t) :: result
        type(value_t), allocatable :: values(:)
        type(status_t) :: status, ending
        logical :: has_ended

        call job_begin(job, worker%root, task, worker%claim%limits, status)
        if (.not. status%ok()) then
            failure = status%message
            return
        end if
        has_ended = .false.
        do while (status%ok() .and. .not. (has_ended .or. worker%is_lost))
            call job_step(job, has_ended, status)
            if (.not. has_ended) call keep_claim(worker)
        end do
        call job_end(job, ending)
        if (worker%is_lost) return
        if (status%ok()) status = ending
        report%wall = job%wall
        report%processor = job%processor
        report%memory = job%memory
        if (status%ok() .and. allocated(job%limit)) then
            report%ended = ENDED_LIMIT
            report%text = job%limit
            return
        end if
        if (status%ok()) call job_result(job, worker%root, task, worker%claim%key, result, values, status)
        if (status%ok()) call send_values(worker, values, status)
        if (.not. status%ok()) then
            failure = status%message
            return
        end if
        report%ended = ENDED_RESULT
        call result_write(result, report%text)
    end subroutine run

    subroutine send_values(worker, values, status)
        !! Those that the scheduler lacks.
        type(worker_t), intent(inout) :: worker
        type(value_t), intent(in) :: values(:)
        type(status_t), intent(out) :: status
        type(string_list_t) :: hashes, missing
        character(len=:), allocatable :: text, answer
        logical :: ok
        integer :: i, k

        do i = 1, size(values)
            call hashes%push(values(i)%hash)
        end do
        call hash_list_write(hashes, text)
        call client_ask(worker%client, 'POST /missing', text, answer, status, worker%options%patience)
        if (.not. status%ok()) return
        call hash_list_read(answer, missing, ok)
        if (.not. ok) then
            status = status_fail(STD_ERR_ARGUMENT, 'the list of missing values has a wrong format')
            return
        end if
        k = 1
        do i = 1, size(values)
            ! in the same order, and equal ones may be named once or each time
            if (k > missing%n) exit
            if (missing%items(k)%s /= values(i)%hash) cycle
            k = k + 1
            if (allocated(values(i)%path)) then
                call file_read_all(values(i)%path, text, status)
            else
                text = values(i)%text
            end if
            if (status%ok()) call client_ask(worker%client, 'PUT /value/'//values(i)%hash, text, answer, status, &
                worker%options%patience)
            if (.not. status%ok()) return
            call keep_claim(worker)
            if (worker%is_lost) return
        end do
    end subroutine send_values

end module fortsched_worker
