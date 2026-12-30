module fortsched_job
    !! One task in a folder of this computer, by doc/TASKS.md: its files are
    !! laid out, its program runs with this folder as its root and within its
    !! limits, and its result is read.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_program
    use fortstd_status, only: status_t, status_fail, STD_ERR_IO
    use fortstd_string, only: builder_t, starts_with, str, string_list_t
    use fortstd_system
    use fortsched_immutable_constants, only: IMMUTABLE_OK
    use fortsched_store_objects, only: file_hash, object_restore
    use fortsched_task
    implicit none
    private

    public :: job_place, job_settle, job_begin, job_step, job_end, job_result

    integer(int64), parameter :: MICRO = 1000_int64, SECOND = 1000000000_int64
    integer(int64), parameter :: FILE_TIME = 315532800_int64*SECOND
    integer(int64), parameter :: FIRST_LOOK = 2000000_int64, LAST_LOOK = 50000000_int64     ! nanoseconds
    integer(int64), parameter :: MOST_TEXT = 536870912_int64            ! bytes of both streams together
    integer, parameter :: OUTPUT_TAG = 1, ERROR_TAG = 2, PROGRAM_TAG = 3
    integer, parameter :: MOST_LINKS = 40

    type, public :: value_t
        !! Something that belongs to a result, as a text or in a file.
        character(len=64) :: hash = ''
        character(len=:), allocatable :: text, path
    end type value_t

    type, public :: running_job_t
        type(program_t), private :: run
        type(queue_t), private :: queue
        type(builder_t), private :: output, error
        type(task_limits_t), private :: limits
        integer(int64), private :: started = 0, next_look = 0, interval = FIRST_LOOK
        integer(int64), private :: written = 0
        integer, private :: n_open = 0
        character(len=:), allocatable :: limit      ! that ended it
        type(program_result_t) :: result
        integer(int64) :: wall = 0, processor = 0, memory = 0   ! microseconds and bytes
    end type running_job_t

contains

    ! before the run

    subroutine job_place(root, store_root, file, code)
        !! Lays out one file of the task. `code` is that of the store.
        character(len=*), intent(in) :: root, store_root
        type(task_file_t), intent(in) :: file
        integer, intent(out) :: code
        type(status_t) :: status
        logical :: shared
        integer :: slash

        slash = index(file%path, '/', back=.true.)
        if (slash > 0) call folder_create(root//'/'//file%path(:slash - 1), status, parents=.true.)
        call object_restore(store_root, file%content%hash, root//'/'//file%path, &
            merge(int(o'755'), int(o'644'), file%is_executable), .true., .false., .false., shared, code)
        if (code /= IMMUTABLE_OK) return
        call file_set_modified(root//'/'//file%path, FILE_TIME, status)
    end subroutine job_place

    subroutine job_settle(root, folder, status)
        !! Makes the other folders, then gives all of them their permissions and
        !! times, each one after everything in it.
        character(len=*), intent(in) :: root, folder
        type(status_t), intent(out) :: status

        call folder_create(root//'/'//folder, status, parents=.true.)
        if (status%ok()) call folder_create(root//'/tmp', status, parents=.true.)
        if (status%ok()) call folder_create(root//'/dev', status, parents=.true.)
        if (status%ok()) call settle(root, status)
    end subroutine job_settle

    recursive subroutine settle(folder, status)
        character(len=*), intent(in) :: folder
        type(status_t), intent(out) :: status
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer :: i

        call folder_list(folder, names, kinds, status)
        do i = 1, names%n
            if (.not. status%ok()) return
            if (kinds(i) == KIND_FOLDER) call settle(folder//'/'//names%items(i)%s, status)
        end do
        if (status%ok()) call file_set_permissions(folder, int(o'755'), status)
        if (status%ok()) call file_set_modified(folder, FILE_TIME, status)
    end subroutine settle

    ! the run

    subroutine job_begin(job, root, task, limits, status)
        type(running_job_t), intent(out) :: job
        character(len=*), intent(in) :: root
        type(task_t), intent(in) :: task
        type(task_limits_t), intent(in) :: limits
        type(status_t), intent(out) :: status
        type(job_t) :: what
        type(status_t) :: closing
        integer :: i

        job%limits = limits
        what%name = task%arguments%items(1)%s
        what%program = what%name
        do i = 2, task%arguments%n
            call what%arguments%push(task%arguments%items(i)%s)
        end do
        allocate (what%environment)
        what%environment = task%variables
        what%root = root
        what%root_folder = task%folder
        what%output%kind = STREAM_PIPE
        what%error%kind = STREAM_PIPE
        call queue_open(job%queue, status)
        if (.not. status%ok()) return
        job%started = time_steady()
        job%next_look = job%started + job%interval
        call program_start(job%run, what, status)
        if (status%ok()) call queue_read(job%queue, job%run%output, OUTPUT_TAG, status)
        if (status%ok()) call queue_read(job%queue, job%run%error, ERROR_TAG, status)
        if (status%ok()) call queue_program(job%queue, job%run, PROGRAM_TAG, status)
        job%n_open = 3
        if (status%ok()) return
        call program_close(job%run, closing)
        call queue_close(job%queue, closing)
    end subroutine job_begin

    subroutine job_step(job, has_ended, status)
        !! Waits a moment for something to happen and keeps the limits. A program
        !! may use more than a limit between two looks, at most 50 ms.
        type(running_job_t), intent(inout) :: job
        logical, intent(out) :: has_ended
        type(status_t), intent(out) :: status
        type(event_t) :: event
        integer(int64) :: now, until

        has_ended = .false.
        until = job%next_look
        if (job%limits%wall > 0 .and. .not. allocated(job%limit)) &
            until = min(until, job%started + job%limits%wall*MICRO)
        call queue_wait(job%queue, event, status, max(0_int64, until - time_steady()))
        if (.not. status%ok()) return
        select case (event%kind)
        case (EVENT_DATA)
            job%written = job%written + len(event%text)
            if (job%written > MOST_TEXT) then
                status = status_fail(STD_ERR_IO, 'the program writes more than '//str(MOST_TEXT)//' bytes of output')
                return
            end if
            if (event%tag == OUTPUT_TAG) then
                call job%output%add(event%text)
            else
                call job%error%add(event%text)
            end if
        case (EVENT_CLOSED)
            job%n_open = job%n_open - 1
        case (EVENT_ENDED)
            job%wall = (time_steady() - job%started)/MICRO
            job%n_open = job%n_open - 1
        end select
        has_ended = job%n_open == 0
        if (has_ended) return
        now = time_steady()
        if (job%limits%written > 0 .and. job%written > job%limits%written) call stop_at(job, 'written')
        if (job%limits%wall > 0 .and. now - job%started >= job%limits%wall*MICRO) call stop_at(job, 'wall')
        if (now < job%next_look) return
        call look(job)
        job%interval = min(2*job%interval, LAST_LOOK)
        job%next_look = time_steady() + job%interval
    end subroutine job_step

    subroutine look(job)
        type(running_job_t), intent(inout) :: job
        type(program_usage_t) :: usage
        type(status_t) :: status

        call program_usage(job%run, usage, status)
        if (.not. status%ok()) return
        job%processor = max(job%processor, usage%cpu_time/MICRO)
        job%memory = max(job%memory, usage%peak_memory)
        job%written = max(job%written, usage%sent)
        call compare(job)
    end subroutine look

    subroutine compare(job)
        type(running_job_t), intent(inout) :: job

        if (job%limits%processor > 0 .and. job%processor > job%limits%processor) call stop_at(job, 'processor')
        if (job%limits%memory > 0 .and. job%memory > job%limits%memory) call stop_at(job, 'memory')
        if (job%limits%written > 0 .and. job%written > job%limits%written) call stop_at(job, 'written')
    end subroutine compare

    subroutine stop_at(job, limit)
        !! The first limit counts.
        type(running_job_t), intent(inout) :: job
        character(len=*), intent(in) :: limit
        type(status_t) :: status

        if (allocated(job%limit)) return
        job%limit = limit
        call program_stop(job%run, status)
    end subroutine stop_at

    subroutine job_end(job, status)
        !! After the end, or before it to stop the program.
        type(running_job_t), intent(inout) :: job
        type(status_t), intent(out) :: status
        type(status_t) :: closing

        if (job%n_open > 0) call program_stop(job%run, status)
        call program_result(job%run, job%result, status, wait=.true.)
        job%processor = max(job%processor, job%result%cpu_time/MICRO)
        job%memory = max(job%memory, job%result%peak_memory)
        ! what no look has seen
        if (.not. allocated(job%limit)) call compare(job)
        call queue_close(job%queue, closing)
        call program_close(job%run, closing)
    end subroutine job_end

    ! after the run

    subroutine job_result(job, root, task, key, result, values, status)
        !! `values` are the contents that the result names.
        type(running_job_t), intent(in) :: job
        character(len=*), intent(in) :: root
        type(task_t), intent(in) :: task
        character(len=64), intent(in) :: key
        type(task_result_t), intent(out) :: result
        type(value_t), allocatable, intent(out) :: values(:)
        type(status_t), intent(out) :: status
        type(string_list_t) :: outputs, walked
        integer :: i, n

        result%task = key
        result%by_signal = job%result%stopped
        result%code = job%result%exit_code
        if (result%by_signal) result%code = result%code - 128
        allocate (result%files(8), values(8))
        n = 0
        call hold_text(job%output, result%output, values(1))
        call hold_text(job%error, result%error, values(2))
        outputs = task%outputs
        call outputs%sort()
        do i = 1, outputs%n
            if (.not. is_below(outputs%items(i)%s)) call add_output(outputs%items(i)%s)
            if (.not. status%ok()) return
        end do
        result%files = result%files(:n)
        values = values(:n + 2)

    contains

        subroutine hold_text(text, content, value)
            type(builder_t), intent(in) :: text
            type(content_t), intent(out) :: content
            type(value_t), intent(out) :: value

            value%text = text%str()
            value%hash = sha256_string(value%text)
            content%hash = value%hash
            content%size = len(value%text, int64)
        end subroutine hold_text

        logical function is_below(path)
            !! In an output that was read before.
            character(len=*), intent(in) :: path
            integer :: k

            is_below = .true.
            do k = 1, walked%n
                if (walked%items(k)%s == '.' .or. starts_with(path, walked%items(k)%s//'/')) return
            end do
            is_below = .false.
        end function is_below

        subroutine add_output(path)
            character(len=*), intent(in) :: path
            character(len=:), allocatable :: real
            type(file_info_t) :: info
            logical :: is_link

            call resolve(root, path, real, info, is_link)
            if (info%kind == KIND_FILE) call add_file(path, real, info)
            if (info%kind /= KIND_FOLDER .or. is_link) return
            call walked%push(path)
            call add_folder(path, real)
        end subroutine add_output

        recursive subroutine add_folder(path, real)
            character(len=*), intent(in) :: path, real
            type(string_list_t) :: names
            integer, allocatable :: kinds(:)
            character(len=:), allocatable :: shown, target
            type(file_info_t) :: info
            logical :: is_link
            integer :: k

            call folder_list(root//'/'//real, names, kinds, status)
            do k = 1, names%n
                if (.not. status%ok()) return
                shown = names%items(k)%s
                if (path /= '.') shown = path//'/'//shown
                if (kinds(k) == KIND_FOLDER) then
                    call add_folder(shown, real//'/'//names%items(k)%s)
                else
                    call resolve(root, real//'/'//names%items(k)%s, target, info, is_link)
                    if (info%kind == KIND_FILE) call add_file(shown, target, info)
                end if
            end do
        end subroutine add_folder

        subroutine add_file(path, real, info)
            character(len=*), intent(in) :: path, real
            type(file_info_t), intent(in) :: info
            type(task_file_t), allocatable :: more_files(:)
            type(value_t), allocatable :: more_values(:)
            type(file_t) :: file
            type(status_t) :: closing
            integer :: code

            if (n + 2 == size(values)) then
                allocate (more_files(2*size(values)), more_values(2*size(values)))
                more_files(:n) = result%files(:n)
                more_values(:n + 2) = values
                call move_alloc(more_files, result%files)
                call move_alloc(more_values, values)
            end if
            n = n + 1
            values(n + 2)%path = root//'/'//real
            if (iand(info%permissions, int(o'400')) == 0) &
                call file_set_permissions(values(n + 2)%path, ior(info%permissions, int(o'400')), status)
            if (status%ok()) call file_open(file, values(n + 2)%path, OPEN_READ, status, follow=.false.)
            if (.not. status%ok()) return
            call file_hash(file, values(n + 2)%hash, code)
            call file_close(file, closing)
            if (code /= IMMUTABLE_OK) status = status_fail(STD_ERR_IO, 'cannot read the output '//path)
            result%files(n)%path = path
            result%files(n)%content = content_t(values(n + 2)%hash, info%size)
            result%files(n)%is_executable = iand(info%permissions, int(o'100')) /= 0
        end subroutine add_file
    end subroutine job_result

    subroutine resolve(root, path, real, info, is_link)
        !! Where `path` leads if links are followed as the program saw them, with
        !! `root` as `/`. Following them from outside could leave it.
        !! `info%kind` is 0 if it leads nowhere. `is_link` belongs to its last part.
        character(len=*), intent(in) :: root, path
        character(len=:), allocatable, intent(out) :: real
        type(file_info_t), intent(out) :: info
        logical, intent(out) :: is_link
        character(len=:), allocatable :: rest, part, target
        type(file_info_t) :: found
        type(status_t) :: status
        integer :: slash, n_links

        real = '.'
        rest = path
        is_link = .false.
        n_links = 0
        call file_info(root, found, status)
        do while (len(rest) > 0)
            slash = index(rest, '/')
            if (slash == 0) slash = len(rest) + 1
            part = rest(:slash - 1)
            rest = rest(min(slash + 1, len(rest) + 1):)
            if (part == '' .or. part == '.') cycle
            if (found%kind /= KIND_FOLDER) return
            if (part == '..') then
                ! above `/` is `/`
                slash = index(real, '/', back=.true.)
                if (slash > 0) real = real(:slash - 1)
                cycle
            end if
            call file_info(root//'/'//real//'/'//part, found, status, follow=.false.)
            if (.not. status%ok()) return
            if (found%kind /= KIND_LINK) then
                real = real//'/'//part
                cycle
            end if
            if (len(rest) == 0) is_link = .true.
            n_links = n_links + 1
            if (n_links > MOST_LINKS) return
            call link_read(root//'/'//real//'/'//part, target, status)
            if (.not. status%ok()) return
            if (starts_with(target, '/')) real = '.'
            rest = target//'/'//rest
            call file_info(root//'/'//real, found, status)
        end do
        info = found
    end subroutine resolve

end module fortsched_job
