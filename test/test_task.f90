program test_task
    !! The files in test/task were written by hand. Their hashes come from
    !! sha256sum and openssl, not from this code.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_read_all
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortsched_task
    implicit none

    character(len=*), parameter :: LF = achar(10)
    character(len=*), parameter :: TASK_KEY = &
        'cd3eb107c47d2104a0beefda4f5d18ba906e7adb97b9c4c31b1d799a33a5ff53'
    type(test_suite_t) :: suite
    character(len=32) :: secret
    integer :: i

    do i = 1, 32
        secret(i:i) = achar(i - 1)
    end do
    call test_suite_init(suite, 'fortsched_task')
    call example_task()
    call example_result()
    call example_messages()
    call example_checks()
    call published_checks()
    call order()
    call refused_tasks()
    call refused_messages()
    call every_change_of_a_byte()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    function content(name) result(text)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text
        type(status_t) :: status
        call file_read_all('test/task/'//name, text, status)
        if (.not. status%ok()) error stop 'cannot read a file of test/task'
    end function content

    subroutine example_task()
        type(task_t) :: task
        character(len=:), allocatable :: text
        logical :: ok
        call test_assert_equal_str(suite, TASK_KEY, sha256_string(content('task')), 'key of the example')
        call task_read(content('task'), task, ok)
        call check(ok, 'read the task')
        call check(task%system == 'x86_64-linux' .and. task%folder == 'work', 'system and folder')
        call check(task%arguments%n == 4, 'four arguments')
        call check(task%arguments%items(1)%s == 'bin/sum', 'the program')
        call test_assert_equal_str(suite, 'line 1'//LF//'line 2', task%arguments%items(3)%s, 'an argument of two lines')
        call check(len(task%arguments%items(4)%s) == 0, 'an empty argument')
        call check(task%variables%n == 2 .and. task%variables%items(2)%s == 'OMP_NUM_THREADS=1', 'variables')
        call check(size(task%files) == 2, 'two files')
        call check(task%files(1)%is_executable .and. .not. task%files(2)%is_executable, 'modes')
        call check(task%files(2)%path == 'data/in put.txt' .and. task%files(2)%content%size == 6, 'path and size')
        call check(task%outputs%n == 1 .and. task%outputs%items(1)%s == 'work/out', 'output')
        call task_write(task, text)
        call test_assert_equal_str(suite, content('task'), text, 'the same bytes again')
    end subroutine example_task

    subroutine example_result()
        type(task_result_t) :: result
        character(len=:), allocatable :: text
        logical :: ok
        call test_assert_equal_str(suite, '1c45ca10829fbdcaa5b03d90d656038389cdea8a18f21a9b4c8e49bdd26e9785', &
            sha256_string(content('result')), 'hash of the example')
        call result_read(content('result'), result, ok)
        call check(ok .and. result%task == TASK_KEY, 'read the result')
        call check(.not. result%by_signal .and. result%code == 0, 'its end')
        call result_write(result, text)
        call test_assert_equal_str(suite, content('result'), text, 'the same bytes again')
        result%by_signal = .true.
        result%code = 11
        call result_write(result, text)
        call check(index(text, LF//'end signal 11'//LF) > 0, 'end by a signal')
        call result_read(text, result, ok)
        call check(ok .and. result%by_signal .and. result%code == 11, 'read it back')
    end subroutine example_result

    subroutine example_messages()
        type(wish_t) :: wish
        type(claim_t) :: claim
        type(report_t) :: report
        type(string_list_t) :: hashes
        character(len=:), allocatable :: text
        integer(int64) :: lease
        logical :: ok
        call wish_read(content('claim-request'), wish, ok)
        call check(ok .and. wish%systems%n > 0, 'read the request of a worker')
        call wish_write(wish, text)
        call test_assert_equal_str(suite, content('claim-request'), text, 'the same request')
        call claim_read(content('claim-answer'), claim, ok)
        call check(ok .and. claim%kind == CLAIM_TASK, 'read the claim')
        call check(claim%id == '7f3a-1' .and. claim%lease == 60000000 .and. claim%limits%wall == 120000000 .and. &
            claim%limits%processor == 0 .and. claim%limits%memory == 268435456 .and. &
            claim%limits%written == 16777216, 'ID, lease and limits')
        call check(claim%key == TASK_KEY .and. claim%task == content('task'), 'the task in it')
        call claim_write(claim, text)
        call test_assert_equal_str(suite, content('claim-answer'), text, 'the same claim')
        call report_read(content('report'), report, ok)
        call check(ok .and. report%ended == ENDED_RESULT .and. report%text == content('result'), 'read the report')
        call check(report%wall == 15000 .and. report%processor == 12000 .and. report%memory == 1048576, 'its use')
        call report_write(report, text)
        call test_assert_equal_str(suite, content('report'), text, 'the same report')
        report%ended = ENDED_LIMIT
        report%text = 'memory'
        call report_write(report, text)
        call check(ends_with(text, 'ended limit memory'//LF), 'a limit')
        report%text = 'memory '
        call report_write(report, text)
        call check(text == '', 'no such limit')
        report%ended = ENDED_FAILURE
        report%text = 'two'//LF//'lines'
        call report_write(report, text)
        call check(ends_with(text, 'ended failure 9 two'//LF//'lines'//LF), 'a failure')
        call claim_read('wait 200000'//LF, claim, ok)
        call check(ok .and. claim%kind == CLAIM_WAIT .and. claim%wait == 200000, 'no task now')
        call claim_read('stop'//LF, claim, ok)
        call check(ok .and. claim%kind == CLAIM_STOP, 'no more tasks')
        call lease_read('lease 5'//LF, lease, ok)
        call check(ok .and. lease == 5, 'an extension')
        call lease_read('stop'//LF, lease, ok)
        call check(ok .and. lease < 0, 'none')
        call hash_list_read(TASK_KEY//LF//TASK_KEY//LF, hashes, ok)
        call check(ok .and. hashes%n == 2, 'a list of hashes')
        call hash_list_read('', hashes, ok)
        call check(ok .and. hashes%n == 0, 'an empty list')
        call hash_list_read(TASK_KEY, hashes, ok)
        call check(.not. ok, 'a list without its last line feed')
    end subroutine example_messages

    subroutine example_checks()
        character(len=64) :: first
        first = request_check(secret, 'POST /claim', 'w1', 1_int64, content('claim-request'))
        call test_assert_equal_str(suite, '53e00de50549b43e6eb4af09a01760cf3166f6bbe4b94703d0634a88a6b0ab33', &
            first, 'check of a request')
        call test_assert_equal_str(suite, '9c6365afc847ef9008744182be500a3a6e58278c77222221020fc406f1718e44', &
            reply_check(secret, first, 200, content('claim-answer')), 'check of its answer')
        call test_assert_equal_str(suite, '7d1294fbeec595e3983d75ec13eb803053066194aabba03c192771fbb42b5cd1', &
            request_check(secret, 'POST /result', 'w1', 2_int64, content('report')), 'check of a report')
    end subroutine example_checks

    subroutine published_checks()
        !! RFC 4231, cases 1, 2 and 6.
        call test_assert_equal_str(suite, 'b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7', &
            keyed_hash(repeat(achar(11), 20), 'Hi There'), 'RFC 4231, case 1')
        call test_assert_equal_str(suite, '5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843', &
            keyed_hash('Jefe', 'what do ya want for nothing?'), 'RFC 4231, case 2')
        call test_assert_equal_str(suite, '60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54', &
            keyed_hash(repeat(achar(170), 131), 'Test Using Larger Than Block-Size Key - Hash Key First'), &
            'RFC 4231, case 6')
    end subroutine published_checks

    function example() result(task)
        type(task_t) :: task
        task%system = 'x86_64-linux'
        task%folder = '.'
        call task%arguments%push('a')
        allocate (task%files(0))
    end function example

    subroutine order()
        type(task_t) :: task, back
        character(len=:), allocatable :: text
        character(len=4) :: name
        logical :: ok
        integer :: i
        task = example()
        call task%outputs%push('b')
        call task%outputs%push('a ')
        call task%outputs%push('a')
        call task%outputs%push(achar(195)//achar(164))
        call task%outputs%push('a'//achar(9))
        call task_write(task, text)
        call test_assert_equal_str(suite, 'output 1 a'//LF//'output 2 a'//achar(9)//LF//'output 2 a '//LF// &
            'output 1 b'//LF//'output 2 '//achar(195)//achar(164)//LF, &
            text(index(text, 'output'):), 'sorted by bytes, the shorter one first')
        task = example()
        deallocate (task%files)
        allocate (task%files(1000))
        do i = 1, 1000
            write (name, '(i4.4)') modulo(i*387, 1000)
            task%files(i)%path = name
            task%files(i)%content%hash = TASK_KEY
            task%files(i)%content%size = modulo(i*387, 1000)
        end do
        call task_write(task, text)
        call task_read(text, back, ok)
        call check(ok .and. size(back%files) == 1000, '1000 files')
        ok = .true.
        do i = 1, size(back%files)
            ok = ok .and. back%files(i)%content%size == i - 1
        end do
        call check(ok, 'in order, each with its content')
        task%files(5)%path = task%files(9)%path
        call task_write(task, text)
        call check(text == '', 'no path twice')
    end subroutine order

    subroutine refused(text, what)
        character(len=*), intent(in) :: text, what
        type(task_t) :: task
        logical :: ok
        call task_read(text, task, ok)
        call check(.not. ok, 'refused: '//what)
    end subroutine refused

    subroutine refused_tasks()
        character(len=*), parameter :: HEAD = 'task 1'//LF//'system x86_64-linux'//LF//'folder 1 .'//LF
        character(len=*), parameter :: START = HEAD//'argument 1 a'//LF
        character(len=*), parameter :: FILE = 'file - '//TASK_KEY//' 1 '
        type(task_t) :: task
        logical :: ok
        call task_read(START, task, ok)
        call check(ok, 'the smallest task')
        call refused('', 'nothing')
        call refused(HEAD, 'no program')
        call refused(START//LF, 'an empty line')
        call refused(START(:len(START) - 1), 'no line feed at the end')
        call refused('task 2'//START(7:), 'another version')
        call refused(HEAD//'argument 01 a'//LF, 'a zero in front')
        call refused(HEAD//'argument +1 a'//LF, 'a sign')
        call refused(HEAD//'argument  1 a'//LF, 'two spaces')
        call refused(HEAD//'argument 2 a'//LF, 'a text that is too short')
        call refused(HEAD//'argument 9223372036854775807 a'//LF, 'a text of the largest size')
        call refused(HEAD//'argument 9223372036854775808 a'//LF, 'a number beyond the largest')
        call refused(HEAD//'argument 18446744073709551617 a'//LF, 'a number that wraps around to 1')
        call refused(HEAD//'argument 1 '//achar(0)//LF, 'a zero byte in an argument')
        call refused(START//'variable 1 a'//LF, 'a variable without =')
        call refused(START//'variable 3 b=1'//LF//'variable 3 a=1'//LF, 'variables out of order')
        call refused(START//'output 1 a'//LF//'output 1 a'//LF, 'an output twice')
        call refused(START//'output 1 a'//LF//'variable 3 a=1'//LF, 'lines out of order')
        call refused(START//FILE//'1 .'//LF, 'a file that is the root')
        call refused(START//FILE//'2 ..'//LF, 'the folder above')
        call refused(START//FILE//'6 a/../b'//LF, 'the folder above inside')
        call refused(START//FILE//'3 a/.'//LF, 'a dot at the end')
        call refused(START//FILE//'2 /a'//LF, 'an absolute path')
        call refused(START//FILE//'2 a/'//LF, 'a / at the end')
        call refused(START//FILE//'4 a//b'//LF, 'an empty part')
        call refused(START//FILE//'0 '//LF, 'an empty path')
        call refused(START//FILE//'4097 '//repeat('a', 4097)//LF, 'a path that is too long')
        call refused(START//'file r'//FILE(7:)//'1 a'//LF, 'another mode')
        call refused(START//'file - '//'CD'//TASK_KEY(3:)//' 1 1 a'//LF, 'a hash in capitals')
        call task_read(START//FILE//'6 a/...b'//LF//'output 1 .'//LF, task, ok)
        call check(ok, 'names that begin with dots, and the root as output')
        task = example()
        task%folder = '../x'
        call check(written(task) == '', 'not written: a folder outside')
        task = example()
        call task%arguments%push('a'//achar(0))
        call check(written(task) == '', 'not written: a zero byte')
    end subroutine refused_tasks

    function written(task) result(text)
        type(task_t), intent(in) :: task
        character(len=:), allocatable :: text
        call task_write(task, text)
    end function written

    subroutine refused_messages()
        type(claim_t) :: claim
        type(wish_t) :: wish
        type(report_t) :: report
        character(len=:), allocatable :: text
        logical :: ok
        text = content('claim-answer')
        text(len(text) - 1:len(text) - 1) = 'X'
        call claim_read(text, claim, ok)
        call check(.not. ok, 'a claim whose task has another key')
        call claim_read(content('claim-answer')//'x', claim, ok)
        call check(.not. ok, 'bytes behind the task')
        call wish_read('worker 1'//LF//'memory 1'//LF//'fixed'//LF//'fixed'//LF, wish, ok)
        call check(.not. ok, 'a line twice')
        text = content('report')
        call report_read(text(:len(text) - 1), report, ok)
        call check(.not. ok, 'a report that is cut')
        text(index(text, '7f3a'):index(text, '7f3a')) = '/'
        call report_read(text, report, ok)
        call check(.not. ok, 'an ID that could be a path')
    end subroutine refused_messages

    subroutine every_change_of_a_byte()
        !! No other bytes may stand for the same task, since they would have
        !! another key. So what is read from a changed text and is still a task
        !! has to give the changed text again.
        type(task_t) :: task
        character(len=:), allocatable :: text, changed
        character(len=1) :: bytes(6)
        integer :: i, k, wrong, accepted
        logical :: ok
        text = content('task')
        bytes = [' ', '0', '1', '/', LF, achar(0)]
        wrong = 0
        accepted = 0
        do i = 1, len(text)
            do k = 1, size(bytes)
                changed = text
                changed(i:i) = bytes(k)
                call task_read(changed, task, ok)
                if (.not. ok) cycle
                accepted = accepted + 1
                if (written(task) /= changed) wrong = wrong + 1
            end do
        end do
        call check(wrong == 0, 'one form for each task')
        call check(accepted > len(text), 'also with other texts and hashes')
    end subroutine every_change_of_a_byte

    logical function ends_with(text, part)
        character(len=*), intent(in) :: text, part
        ends_with = len(text) >= len(part)
        if (ends_with) ends_with = text(len(text) - len(part) + 1:) == part
    end function ends_with

end program test_task
