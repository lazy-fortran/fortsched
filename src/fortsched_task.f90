module fortsched_task
    !! Tasks for workers: the messages of version 1 in doc/TASKS.md as records.
    !! A reader refuses everything that the format does not allow. A writer
    !! sorts what has to be sorted and gives an empty text for a record that
    !! the format cannot hold.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_string, only: builder_t, string_list_t, str
    implicit none
    private

    public :: task_write, task_read, result_write, result_read
    public :: wish_write, wish_read, claim_write, claim_read
    public :: lease_write, lease_read, report_write, report_read
    public :: hash_list_write, hash_list_read
    public :: request_check, reply_check, keyed_hash
    public :: is_hash, is_task_id, is_task_path

    integer, parameter, public :: CLAIM_WAIT = 1, CLAIM_STOP = 2, CLAIM_TASK = 3
    integer, parameter, public :: ENDED_RESULT = 1, ENDED_LIMIT = 2, ENDED_FAILURE = 3

    type, public :: content_t
        character(len=64) :: hash = ''
        integer(int64) :: size = 0              ! bytes
    end type content_t

    type, public :: task_file_t
        character(len=:), allocatable :: path
        type(content_t) :: content
        logical :: is_executable = .false.
    end type task_file_t

    type, public :: task_t
        character(len=:), allocatable :: system, folder
        type(string_list_t) :: arguments        ! the first one is the program
        type(string_list_t) :: variables        ! NAME=VALUE
        type(task_file_t), allocatable :: files(:)
        type(string_list_t) :: outputs
    end type task_t

    type, public :: task_result_t
        character(len=64) :: task = ''
        logical :: by_signal = .false.
        integer(int64) :: code = 0              ! exit code or number of the signal
        type(content_t) :: output, error
        type(task_file_t), allocatable :: files(:)
    end type task_result_t

    type, public :: task_limits_t
        !! Microseconds and bytes. 0 is no limit.
        integer(int64) :: wall = 0, processor = 0, memory = 0, written = 0
    end type task_limits_t

    type, public :: wish_t
        !! What a worker says when it asks for a task.
        type(string_list_t) :: systems
        integer(int64) :: memory = 0
        logical :: is_fixed = .false.           ! cannot extend its claim
    end type wish_t

    type, public :: claim_t
        integer :: kind = CLAIM_STOP
        integer(int64) :: wait = 0              ! microseconds, of CLAIM_WAIT
        character(len=:), allocatable :: id, task
        character(len=64) :: key = ''
        integer(int64) :: lease = 0
        type(task_limits_t) :: limits
    end type claim_t

    type, public :: report_t
        character(len=:), allocatable :: id
        integer(int64) :: wall = 0, processor = 0, memory = 0
        integer :: ended = ENDED_FAILURE
        character(len=:), allocatable :: text   ! the result, the limit or the reason
    end type report_t

    type :: reader_t
        character(len=:), allocatable :: text
        integer :: at = 1
        logical :: ok = .true.
    end type reader_t

    character(len=*), parameter :: LF = achar(10)
    character(len=*), parameter :: LIMIT_NAMES(4) = [character(len=9) :: 'wall', 'processor', 'memory', 'written']

contains

    ! task

    subroutine task_write(task, text)
        !! The key of the task is `sha256_string(text)`.
        type(task_t), intent(in) :: task
        character(len=:), allocatable, intent(out) :: text
        type(builder_t) :: b
        type(task_t) :: back
        logical :: ok
        integer :: i

        text = ''
        if (.not. (allocated(task%system) .and. allocated(task%folder))) return
        call b%add('task 1'//LF//'system '//task%system//LF)
        call add_text(b, 'folder ', task%folder)
        do i = 1, task%arguments%n
            call add_text(b, 'argument ', task%arguments%items(i)%s)
        end do
        call add_sorted(b, 'variable ', task%variables)
        if (allocated(task%files)) call add_files(b, task%files)
        call add_sorted(b, 'output ', task%outputs)
        call task_read(b%str(), back, ok)
        if (ok) text = b%str()
    end subroutine task_write

    subroutine task_read(text, task, ok)
        character(len=*), intent(in) :: text
        type(task_t), intent(out) :: task
        logical, intent(out) :: ok
        type(reader_t) :: r
        character(len=:), allocatable :: item

        r%text = text
        call expect(r, 'task 1'//LF)
        call expect(r, 'system ')
        call read_rest_of_line(r, task%system)
        if (r%ok) r%ok = is_system(task%system)
        call expect(r, 'folder ')
        call read_text(r, task%folder)
        if (r%ok) r%ok = is_place(task%folder)
        do while (has(r, 'argument '))
            call expect(r, 'argument ')
            call read_text(r, item)
            if (r%ok) r%ok = index(item, achar(0)) == 0
            if (r%ok) call task%arguments%push(item)
        end do
        if (task%arguments%n == 0) r%ok = .false.
        do while (has(r, 'variable '))
            call expect(r, 'variable ')
            call read_text(r, item)
            if (r%ok) r%ok = index(item, achar(0)) == 0 .and. index(item, '=') > 1
            if (r%ok) call push_next(r, task%variables, item)
        end do
        call read_files(r, task%files)
        do while (has(r, 'output '))
            call expect(r, 'output ')
            call read_text(r, item)
            if (r%ok) r%ok = is_place(item)
            if (r%ok) call push_next(r, task%outputs, item)
        end do
        ok = at_end(r)
    end subroutine task_read

    ! result

    subroutine result_write(result, text)
        type(task_result_t), intent(in) :: result
        character(len=:), allocatable, intent(out) :: text
        type(builder_t) :: b
        type(task_result_t) :: back
        logical :: ok

        call b%add('result 1'//LF//'task '//result%task//LF)
        if (result%by_signal) then
            call b%add('end signal '//str(result%code)//LF)
        else
            call b%add('end exit '//str(result%code)//LF)
        end if
        call b%add('stdout '//result%output%hash//' '//str(result%output%size)//LF)
        call b%add('stderr '//result%error%hash//' '//str(result%error%size)//LF)
        if (allocated(result%files)) call add_files(b, result%files)
        text = b%str()
        call result_read(text, back, ok)
        if (.not. ok) text = ''
    end subroutine result_write

    subroutine result_read(text, result, ok)
        character(len=*), intent(in) :: text
        type(task_result_t), intent(out) :: result
        logical, intent(out) :: ok
        type(reader_t) :: r

        r%text = text
        call expect(r, 'result 1'//LF//'task ')
        call read_hash(r, result%task)
        call expect(r, LF//'end ')
        result%by_signal = has(r, 'signal ')
        if (result%by_signal) then
            call expect(r, 'signal ')
        else
            call expect(r, 'exit ')
        end if
        call read_number(r, result%code)
        call expect(r, LF//'stdout ')
        call read_content(r, result%output)
        call expect(r, LF//'stderr ')
        call read_content(r, result%error)
        call expect(r, LF)
        call read_files(r, result%files)
        ok = at_end(r)
    end subroutine result_read

    ! messages

    subroutine wish_write(wish, text)
        type(wish_t), intent(in) :: wish
        character(len=:), allocatable, intent(out) :: text
        type(builder_t) :: b
        type(wish_t) :: back
        logical :: ok
        integer :: i

        call b%add('worker 1'//LF)
        do i = 1, wish%systems%n
            call b%add('system '//wish%systems%items(i)%s//LF)
        end do
        call b%add('memory '//str(wish%memory)//LF)
        if (wish%is_fixed) call b%add('fixed'//LF)
        text = b%str()
        call wish_read(text, back, ok)
        if (.not. ok) text = ''
    end subroutine wish_write

    subroutine wish_read(text, wish, ok)
        character(len=*), intent(in) :: text
        type(wish_t), intent(out) :: wish
        logical, intent(out) :: ok
        type(reader_t) :: r
        character(len=:), allocatable :: name

        r%text = text
        call expect(r, 'worker 1'//LF)
        do while (has(r, 'system '))
            call expect(r, 'system ')
            call read_rest_of_line(r, name)
            if (r%ok) r%ok = is_system(name)
            if (r%ok) call wish%systems%push(name)
        end do
        call expect(r, 'memory ')
        call read_number(r, wish%memory)
        call expect(r, LF)
        wish%is_fixed = has(r, 'fixed'//LF)
        if (wish%is_fixed) call expect(r, 'fixed'//LF)
        ok = at_end(r)
    end subroutine wish_read

    subroutine claim_write(claim, text)
        !! The key is taken from the task.
        type(claim_t), intent(in) :: claim
        character(len=:), allocatable, intent(out) :: text
        type(claim_t) :: back
        logical :: ok

        text = ''
        select case (claim%kind)
        case (CLAIM_WAIT)
            text = 'wait '//str(claim%wait)//LF
        case (CLAIM_STOP)
            text = 'stop'//LF
        case (CLAIM_TASK)
            if (.not. (allocated(claim%id) .and. allocated(claim%task))) return
            text = 'claim 1'//LF//'id '//claim%id//LF//'lease '//str(claim%lease)//LF// &
                'wall '//str(claim%limits%wall)//LF//'processor '//str(claim%limits%processor)//LF// &
                'memory '//str(claim%limits%memory)//LF//'written '//str(claim%limits%written)//LF// &
                'key '//sha256_string(claim%task)//LF//'task '//str(len(claim%task))//LF//claim%task
        end select
        call claim_read(text, back, ok)
        if (.not. ok) text = ''
    end subroutine claim_write

    subroutine claim_read(text, claim, ok)
        !! Also checks that the task belongs to its key, but not the task.
        character(len=*), intent(in) :: text
        type(claim_t), intent(out) :: claim
        logical, intent(out) :: ok
        type(reader_t) :: r

        r%text = text
        if (has(r, 'wait ')) then
            claim%kind = CLAIM_WAIT
            call expect(r, 'wait ')
            call read_number(r, claim%wait)
            call expect(r, LF)
        else if (has(r, 'stop')) then
            claim%kind = CLAIM_STOP
            call expect(r, 'stop'//LF)
        else
            claim%kind = CLAIM_TASK
            call expect(r, 'claim 1'//LF//'id ')
            call read_rest_of_line(r, claim%id)
            if (r%ok) r%ok = is_task_id(claim%id)
            call expect(r, 'lease ')
            call read_number(r, claim%lease)
            call expect(r, LF//'wall ')
            call read_number(r, claim%limits%wall)
            call expect(r, LF//'processor ')
            call read_number(r, claim%limits%processor)
            call expect(r, LF//'memory ')
            call read_number(r, claim%limits%memory)
            call expect(r, LF//'written ')
            call read_number(r, claim%limits%written)
            call expect(r, LF//'key ')
            call read_hash(r, claim%key)
            call expect(r, LF//'task ')
            call read_block(r, claim%task)
            if (r%ok) r%ok = sha256_string(claim%task) == claim%key
        end if
        ok = at_end(r)
    end subroutine claim_read

    subroutine lease_write(lease, text)
        !! Answer to an extension. A negative lease stops the job.
        integer(int64), intent(in) :: lease
        character(len=:), allocatable, intent(out) :: text

        text = 'stop'//LF
        if (lease >= 0) text = 'lease '//str(lease)//LF
    end subroutine lease_write

    subroutine lease_read(text, lease, ok)
        character(len=*), intent(in) :: text
        integer(int64), intent(out) :: lease
        logical, intent(out) :: ok
        type(reader_t) :: r

        r%text = text
        lease = -1
        if (has(r, 'stop')) then
            call expect(r, 'stop'//LF)
        else
            call expect(r, 'lease ')
            call read_number(r, lease)
            call expect(r, LF)
        end if
        ok = at_end(r)
    end subroutine lease_read

    subroutine report_write(report, text)
        type(report_t), intent(in) :: report
        character(len=:), allocatable, intent(out) :: text
        type(report_t) :: back
        logical :: ok

        text = ''
        if (.not. (allocated(report%id) .and. allocated(report%text))) return
        text = 'report 1'//LF//'id '//report%id//LF//'wall '//str(report%wall)//LF// &
            'processor '//str(report%processor)//LF//'memory '//str(report%memory)//LF
        select case (report%ended)
        case (ENDED_RESULT)
            text = text//'ended result'//LF//'result '//str(len(report%text))//LF//report%text
        case (ENDED_LIMIT)
            text = text//'ended limit '//report%text//LF
        case (ENDED_FAILURE)
            text = text//'ended failure '//str(len(report%text))//' '//report%text//LF
        end select
        call report_read(text, back, ok)
        if (.not. ok) text = ''
    end subroutine report_write

    subroutine report_read(text, report, ok)
        !! The result inside is not read.
        character(len=*), intent(in) :: text
        type(report_t), intent(out) :: report
        logical, intent(out) :: ok
        type(reader_t) :: r

        r%text = text
        call expect(r, 'report 1'//LF//'id ')
        call read_rest_of_line(r, report%id)
        if (r%ok) r%ok = is_task_id(report%id)
        call expect(r, 'wall ')
        call read_number(r, report%wall)
        call expect(r, LF//'processor ')
        call read_number(r, report%processor)
        call expect(r, LF//'memory ')
        call read_number(r, report%memory)
        call expect(r, LF//'ended ')
        if (has(r, 'result')) then
            report%ended = ENDED_RESULT
            call expect(r, 'result'//LF//'result ')
            call read_block(r, report%text)
        else if (has(r, 'limit ')) then
            report%ended = ENDED_LIMIT
            call expect(r, 'limit ')
            call read_rest_of_line(r, report%text)
            if (r%ok) r%ok = len_trim(report%text) == len(report%text) .and. any(LIMIT_NAMES == report%text)
        else
            report%ended = ENDED_FAILURE
            call expect(r, 'failure ')
            call read_text(r, report%text)
        end if
        ok = at_end(r)
    end subroutine report_read

    subroutine hash_list_write(list, text)
        type(string_list_t), intent(in) :: list
        character(len=:), allocatable, intent(out) :: text
        type(builder_t) :: b
        integer :: i

        do i = 1, list%n
            call b%add(list%items(i)%s//LF)
        end do
        text = b%str()
    end subroutine hash_list_write

    subroutine hash_list_read(text, list, ok)
        character(len=*), intent(in) :: text
        type(string_list_t), intent(out) :: list
        logical, intent(out) :: ok
        type(reader_t) :: r
        character(len=64) :: hash

        r%text = text
        do while (r%ok .and. r%at <= len(text))
            call read_hash(r, hash)
            call expect(r, LF)
            if (r%ok) call list%push(hash)
        end do
        ok = at_end(r)
    end subroutine hash_list_read

    ! check of messages

    function request_check(key, action, worker, number, body) result(check)
        !! `action` is the method, a space and the path.
        character(len=*), intent(in) :: key, action, worker, body
        integer(int64), intent(in) :: number
        character(len=64) :: check

        check = keyed_hash(key, 'request'//LF//action//LF//worker//LF//str(number)//LF// &
            sha256_string(body)//LF)
    end function request_check

    function reply_check(key, request, status, body) result(check)
        !! `request` is the check of the request that is answered.
        character(len=*), intent(in) :: key, body
        character(len=64), intent(in) :: request
        integer, intent(in) :: status
        character(len=64) :: check

        check = keyed_hash(key, 'reply'//LF//request//LF//str(status)//LF//sha256_string(body)//LF)
    end function reply_check

    function keyed_hash(key, text) result(hash)
        !! HMAC-SHA-256 of RFC 2104.
        character(len=*), intent(in) :: key, text
        character(len=64) :: hash
        integer, parameter :: BLOCK = 64
        character(len=BLOCK) :: inner, outer
        character(len=:), allocatable :: short
        integer :: i, byte

        short = key
        if (len(key) > BLOCK) short = bytes_of(sha256_string(key))
        do i = 1, BLOCK
            byte = 0
            if (i <= len(short)) byte = ichar(short(i:i))
            inner(i:i) = achar(ieor(byte, 54))
            outer(i:i) = achar(ieor(byte, 92))
        end do
        hash = sha256_string(outer//bytes_of(sha256_string(inner//text)))
    end function keyed_hash

    pure function bytes_of(hash) result(bytes)
        character(len=64), intent(in) :: hash
        character(len=32) :: bytes
        integer :: i

        do i = 1, 32
            bytes(i:i) = achar(hex_byte(hash, i))
        end do
    end function bytes_of

    pure integer function hex_byte(hash, i)
        character(len=64), intent(in) :: hash
        integer, intent(in) :: i
        character(len=*), parameter :: DIGITS = '0123456789abcdef'

        hex_byte = 16*(index(DIGITS, hash(2*i - 1:2*i - 1)) - 1) + index(DIGITS, hash(2*i:2*i)) - 1
    end function hex_byte

    ! parts of a line

    subroutine add_text(b, word, text)
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: word, text

        call b%add(word//str(len(text))//' '//text//LF)
    end subroutine add_text

    subroutine add_sorted(b, word, list)
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: word
        type(string_list_t), intent(in) :: list
        integer :: order(list%n), i

        call sort(list, order)
        do i = 1, list%n
            call add_text(b, word, list%items(order(i))%s)
        end do
    end subroutine add_sorted

    subroutine add_files(b, files)
        type(builder_t), intent(inout) :: b
        type(task_file_t), intent(in) :: files(:)
        type(string_list_t) :: paths
        integer :: order(size(files)), i

        do i = 1, size(files)
            if (allocated(files(i)%path)) then
                call paths%push(files(i)%path)
            else
                call paths%push('')             ! refused by the reader
            end if
        end do
        call sort(paths, order)
        do i = 1, size(files)
            associate (file => files(order(i)))
                call add_text(b, 'file '//merge('x', '-', file%is_executable)//' '//file%content%hash//' '// &
                    str(file%content%size)//' ', paths%items(order(i))%s)
            end associate
        end do
    end subroutine add_files

    subroutine sort(list, order)
        !! By merging, from pairs to the whole list.
        type(string_list_t), intent(in) :: list
        integer, intent(out) :: order(list%n)
        integer :: other(list%n), width, first, middle, last, i, j, k

        order = [(i, i=1, list%n)]
        width = 1
        do while (width < list%n)
            do first = 1, list%n, 2*width
                middle = min(first + width, list%n + 1)
                last = min(first + 2*width, list%n + 1)
                i = first
                j = middle
                do k = first, last - 1
                    if (j >= last) then
                        other(k) = order(i)
                        i = i + 1
                    else if (i >= middle) then
                        other(k) = order(j)
                        j = j + 1
                    else if (is_before(list%items(order(j))%s, list%items(order(i))%s)) then
                        other(k) = order(j)
                        j = j + 1
                    else
                        other(k) = order(i)
                        i = i + 1
                    end if
                end do
            end do
            order = other
            width = 2*width
        end do
    end subroutine sort

    pure logical function is_before(a, b)
        !! By bytes. A longer text follows its own beginning, also if it goes on
        !! with blanks, which Fortran's comparison ignores.
        character(len=*), intent(in) :: a, b
        integer :: i

        do i = 1, min(len(a), len(b))
            if (a(i:i) == b(i:i)) cycle
            is_before = ichar(a(i:i)) < ichar(b(i:i))
            return
        end do
        is_before = len(a) < len(b)
    end function is_before

    pure logical function has(r, word)
        type(reader_t), intent(in) :: r
        character(len=*), intent(in) :: word

        has = r%ok .and. len(r%text) - r%at + 1 >= len(word)
        if (has) has = r%text(r%at:r%at + len(word) - 1) == word
    end function has

    subroutine expect(r, word)
        type(reader_t), intent(inout) :: r
        character(len=*), intent(in) :: word

        r%ok = has(r, word)
        if (r%ok) r%at = r%at + len(word)
    end subroutine expect

    pure logical function at_end(r)
        type(reader_t), intent(in) :: r

        at_end = r%ok .and. r%at == len(r%text) + 1
    end function at_end

    subroutine read_number(r, number)
        type(reader_t), intent(inout) :: r
        integer(int64), intent(out) :: number
        integer :: first, digit

        number = 0
        first = r%at
        do while (r%ok .and. r%at <= len(r%text))
            digit = index('0123456789', r%text(r%at:r%at)) - 1
            if (digit < 0) exit
            if (r%at > first .and. number == 0) r%ok = .false.      ! a zero in front
            if (number > (huge(number) - digit)/10) r%ok = .false.
            if (.not. r%ok) return
            number = 10*number + digit
            r%at = r%at + 1
        end do
        if (r%at == first) r%ok = .false.
    end subroutine read_number

    subroutine read_hash(r, hash)
        type(reader_t), intent(inout) :: r
        character(len=64), intent(out) :: hash

        hash = ''
        if (r%ok) r%ok = len(r%text) - r%at + 1 >= 64
        if (.not. r%ok) return
        hash = r%text(r%at:r%at + 63)
        r%ok = is_hash(hash)
        r%at = r%at + 64
    end subroutine read_hash

    subroutine read_content(r, content)
        type(reader_t), intent(inout) :: r
        type(content_t), intent(out) :: content

        call read_hash(r, content%hash)
        call expect(r, ' ')
        call read_number(r, content%size)
    end subroutine read_content

    subroutine take(r, n, text)
        type(reader_t), intent(inout) :: r
        integer(int64), intent(in) :: n
        character(len=:), allocatable, intent(out) :: text

        if (r%ok) r%ok = n <= len(r%text) - r%at + 1
        if (r%ok) then
            text = r%text(r%at:r%at + int(n) - 1)
            r%at = r%at + int(n)
        else
            text = ''
        end if
    end subroutine take

    subroutine read_text(r, text)
        !! A counted text and the end of its line.
        type(reader_t), intent(inout) :: r
        character(len=:), allocatable, intent(out) :: text
        integer(int64) :: n

        call read_number(r, n)
        call expect(r, ' ')
        call take(r, n, text)
        call expect(r, LF)
    end subroutine read_text

    subroutine read_block(r, text)
        !! A size, the end of its line and that many bytes.
        type(reader_t), intent(inout) :: r
        character(len=:), allocatable, intent(out) :: text
        integer(int64) :: n

        call read_number(r, n)
        call expect(r, LF)
        call take(r, n, text)
    end subroutine read_block

    subroutine read_rest_of_line(r, text)
        type(reader_t), intent(inout) :: r
        character(len=:), allocatable, intent(out) :: text
        integer :: n

        n = 0
        if (r%ok) n = index(r%text(r%at:), LF)
        if (n == 0) r%ok = .false.
        call take(r, int(max(0, n - 1), int64), text)
        call expect(r, LF)
    end subroutine read_rest_of_line

    subroutine read_files(r, files)
        type(reader_t), intent(inout) :: r
        type(task_file_t), allocatable, intent(out) :: files(:)
        type(task_file_t), allocatable :: grown(:)
        type(task_file_t) :: file
        integer :: n

        n = 0
        allocate (files(16))
        do while (has(r, 'file '))
            call expect(r, 'file ')
            file%is_executable = has(r, 'x ')
            if (file%is_executable) then
                call expect(r, 'x ')
            else
                call expect(r, '- ')
            end if
            call read_content(r, file%content)
            call expect(r, ' ')
            call read_text(r, file%path)
            if (r%ok) r%ok = is_task_path(file%path)
            if (r%ok .and. n > 0) r%ok = is_before(files(n)%path, file%path)
            if (.not. r%ok) exit
            if (n == size(files)) then
                allocate (grown(2*n))
                grown(:n) = files
                call move_alloc(grown, files)
            end if
            n = n + 1
            files(n) = file
        end do
        files = files(:n)
    end subroutine read_files

    subroutine push_next(r, list, item)
        type(reader_t), intent(inout) :: r
        type(string_list_t), intent(inout) :: list
        character(len=*), intent(in) :: item

        if (list%n > 0) r%ok = is_before(list%items(list%n)%s, item)
        if (r%ok) call list%push(item)
    end subroutine push_next

    pure logical function is_hash(text)
        character(len=*), intent(in) :: text

        is_hash = len(text) == 64 .and. verify(text, '0123456789abcdef') == 0
    end function is_hash

    pure logical function is_task_id(text)
        character(len=*), intent(in) :: text

        is_task_id = len(text) >= 1 .and. len(text) <= 64 .and. &
            verify(text, 'abcdefghijklmnopqrstuvwxyz0123456789-') == 0
    end function is_task_id

    pure logical function is_system(text)
        character(len=*), intent(in) :: text

        is_system = len(text) >= 1 .and. len(text) <= 64 .and. &
            verify(text, 'abcdefghijklmnopqrstuvwxyz0123456789_-') == 0
    end function is_system

    pure logical function is_place(path)
        !! The root of the job or something in it.
        character(len=*), intent(in) :: path

        is_place = is_task_path(path)
        if (len(path) == 1) is_place = is_place .or. path == '.'
    end function is_place

    pure logical function is_task_path(path)
        !! Relative, without empty parts, "." and "..".
        character(len=*), intent(in) :: path
        integer :: first, i

        is_task_path = .false.
        if (len(path) < 1 .or. len(path) > 4096) return
        if (index(path, achar(0)) > 0) return
        first = 1
        do i = 1, len(path) + 1
            if (i <= len(path)) then
                if (path(i:i) /= '/') cycle
            end if
            select case (i - first)
            case (0)
                return
            case (1)
                if (path(first:i - 1) == '.') return
            case (2)
                if (path(first:i - 1) == '..') return
            end select
            first = i + 1
        end do
        is_task_path = .true.
    end function is_task_path

end module fortsched_task
