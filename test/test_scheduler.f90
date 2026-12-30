program test_scheduler
    !! The scheduler with a clock of the test, then the server with a worker
    !! that writes its requests by hand.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_network, only: connection_t, network_close, network_connect, network_receive, network_send
    use fortstd_status, only: status_t
    use fortstd_string, only: str, starts_with
    use fortstd_system, only: folder_create_temporary, folder_remove_tree
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortweb_message, only: http_message_t
    use fortsched_immutable_store, only: immutable_store_init, immutable_store_t
    use fortsched_scheduler
    use fortsched_task
    use fortsched_task_server
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=*), parameter :: LF = achar(10), CR = achar(13)//achar(10)
    character(len=*), parameter :: WISH = 'worker 1'//LF//'system x86_64-linux'//LF//'memory 1000000'//LF
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(immutable_store_t) :: store
    character(len=:), allocatable :: root
    integer :: code

    call test_suite_init(suite, 'fortsched_scheduler')
    call folder_create_temporary('fortsched-scheduler', root, status)
    if (.not. status%ok()) error stop 'no temporary folder'
    call immutable_store_init(store, root, code)
    if (code /= 0) error stop 'no store'
    call way_of_a_task()
    call values()
    call choice()
    call late_workers()
    call failures()
    call two_results()
    call checks()
    call over_the_network()
    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine open(s)
        type(scheduler_t), intent(out) :: s
        call scheduler_open(s, root, status)
        call check(status%ok(), 'open a scheduler')
    end subroutine open

    function named(name) result(task)
        character(len=*), intent(in) :: name
        type(task_t) :: task
        task%system = 'x86_64-linux'
        task%folder = '.'
        call task%arguments%push(name)
    end function named

    subroutine add(s, name, limits, key)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        type(task_limits_t), intent(in) :: limits
        character(len=64), intent(out) :: key
        call scheduler_add(s, named(name), limits, key, status)
        call check(status%ok(), 'add '//name)
    end subroutine add

    subroutine ask(s, action, body, now, answer, worker, range)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: action, body
        integer(int64), intent(in) :: now
        type(http_message_t), intent(out) :: answer
        character(len=*), intent(in), optional :: worker, range
        type(http_message_t) :: request
        request%method = action(:index(action, ' ') - 1)
        request%target = action(index(action, ' ') + 1:)
        request%body = body
        call request%names%push('fortsched-worker')
        if (present(worker)) then
            call request%values%push(worker)
        else
            call request%values%push('w1')
        end if
        if (present(range)) then
            call request%names%push('range')
            call request%values%push(range)
        end if
        call scheduler_answer(s, request, now, answer)
    end subroutine ask

    subroutine take(s, wish, now, claim, worker)
        type(scheduler_t), intent(inout) :: s
        character(len=*), intent(in) :: wish
        integer(int64), intent(in) :: now
        type(claim_t), intent(out) :: claim
        character(len=*), intent(in), optional :: worker
        type(http_message_t) :: answer
        logical :: ok
        call ask(s, 'POST /claim', wish, now, answer, worker)
        call claim_read(answer%body, claim, ok)
        if (.not. ok .or. answer%status /= 200) call check(.false., 'an answer to a request for a task')
    end subroutine take

    function result_of(key, output) result(text)
        character(len=*), intent(in) :: key, output
        character(len=:), allocatable :: text
        text = 'result 1'//LF//'task '//key//LF//'end exit 0'//LF//'stdout '//sha256_string(output)//' '// &
            str(len(output))//LF//'stderr '//sha256_string('')//' 0'//LF
    end function result_of

    function report_of(claim, ended) result(text)
        type(claim_t), intent(in) :: claim
        character(len=*), intent(in) :: ended
        character(len=:), allocatable :: text
        text = 'report 1'//LF//'id '//claim%id//LF//'wall 5'//LF//'processor 4'//LF//'memory 3'//LF//ended
    end function report_of

    subroutine send_result(s, claim, output, now, code)
        type(scheduler_t), intent(inout) :: s
        type(claim_t), intent(in) :: claim
        character(len=*), intent(in) :: output
        integer(int64), intent(in) :: now
        integer, intent(out) :: code
        type(http_message_t) :: answer
        character(len=:), allocatable :: text
        call ask(s, 'PUT /value/'//sha256_string(output), output, now, answer)
        call ask(s, 'PUT /value/'//sha256_string(''), '', now, answer)
        text = result_of(claim%key, output)
        call ask(s, 'POST /result', report_of(claim, 'ended result'//LF//'result '//str(len(text))//LF//text), &
            now, answer)
        code = answer%status
    end subroutine send_result

    subroutine way_of_a_task()
        type(scheduler_t) :: s
        type(claim_t) :: claim
        type(ended_task_t) :: ended
        type(http_message_t) :: answer
        character(len=64) :: key, again
        character(len=:), allocatable :: text
        integer :: code
        call open(s)
        call take(s, WISH, 0_int64, claim)
        call check(claim%kind == CLAIM_WAIT, 'nothing to do yet')
        call add(s, 'a', task_limits_t(wall=7, processor=6, memory=5, written=4), key)
        call add(s, 'a', task_limits_t(), again)
        call check(key == again .and. scheduler_open_tasks(s) == 1, 'the same task is one task')
        call take(s, WISH, 0_int64, claim)
        call check(claim%kind == CLAIM_TASK .and. claim%key == key, 'the task')
        call check(claim%limits%wall == 7 .and. claim%limits%processor == 6 .and. claim%limits%memory == 5 .and. &
            claim%limits%written == 4, 'its limits')
        call check(sha256_string(claim%task) == key, 'its text')
        text = result_of(key, 'never sent')
        call ask(s, 'POST /result', report_of(claim, 'ended result'//LF//'result '//str(len(text))//LF//text), &
            0_int64, answer)
        call check(answer%status == 400, 'a result whose values are missing')
        text = result_of(repeat('0', 64), '')
        call ask(s, 'PUT /value/'//sha256_string(''), '', 0_int64, answer)
        call ask(s, 'POST /result', report_of(claim, 'ended result'//LF//'result '//str(len(text))//LF//text), &
            0_int64, answer)
        call check(answer%status == 400, 'the result of another task')
        call check(.not. scheduler_next_ended(s, ended), 'not ended yet')
        call send_result(s, claim, 'answer', 0_int64, code)
        call check(code == 200, 'its result')
        call check(scheduler_next_ended(s, ended), 'ended')
        call check(ended%key == key .and. ended%report%ended == ENDED_RESULT .and. ended%attempts == 1, 'by a result')
        call test_assert_equal_str(suite, result_of(key, 'answer'), ended%report%text, 'with these bytes')
        call check(ended%report%wall == 5 .and. ended%report%processor == 4 .and. ended%report%memory == 3, 'its use')
        call send_result(s, claim, 'answer', 0_int64, code)
        call check(code == 200 .and. .not. scheduler_next_ended(s, ended), 'a report twice counts once')
        call check(scheduler_open_tasks(s) == 0, 'nothing is open')
        call scheduler_stop(s)
        call take(s, WISH, 0_int64, claim)
        call check(claim%kind == CLAIM_STOP, 'the worker may go')
    end subroutine way_of_a_task

    subroutine values()
        type(scheduler_t) :: s
        type(http_message_t) :: answer
        type(task_t) :: task
        character(len=64) :: key, name
        character(len=*), parameter :: ABSENT = &
            'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b856'
        call open(s)
        name = sha256_string('0123456789')
        task = named('b')
        allocate (task%files(1))
        task%files(1)%path = 'b'
        task%files(1)%content%hash = name
        task%files(1)%content%size = 10
        call scheduler_add(s, task, task_limits_t(), key, status)
        call check(.not. status%ok(), 'a task whose file is not in the store')
        call ask(s, 'PUT /value/'//name, '012345678', 0_int64, answer)
        call check(answer%status == 400, 'a value with another hash')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer)
        call check(answer%status == 404, 'is not there')
        call ask(s, 'POST /missing', name//LF, 0_int64, answer)
        call test_assert_equal_str(suite, name//LF, answer%body, 'and is missing')
        call ask(s, 'PUT /value/'//name, '0123456789', 0_int64, answer)
        call check(answer%status == 200, 'the right one')
        call ask(s, 'POST /missing', name//LF//repeat('0', 64)//LF, 0_int64, answer)
        call test_assert_equal_str(suite, repeat('0', 64)//LF, answer%body, 'only the other one is missing')
        call scheduler_add(s, task, task_limits_t(), key, status)
        call check(status%ok(), 'now the task can be added')
        call ask(s, 'GET /value/'//key, '', 0_int64, answer)
        call test_assert_equal_str(suite, key, sha256_string(answer%body), 'a task is a value')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer)
        call check(answer%status == 200 .and. answer%body == '0123456789', 'a whole value')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer, range='bytes=2-4')
        call check(answer%status == 206 .and. answer%body == '234', 'a part')
        call test_assert_equal_str(suite, 'bytes 2-4/10', answer%header('Content-Range'), 'named as such')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer, range='bytes=8-100')
        call check(answer%status == 206 .and. answer%body == '89', 'a part beyond the end')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer, range='bytes=9-')
        call check(answer%status == 206 .and. answer%body == '9', 'the last byte')
        call ask(s, 'GET /value/'//name, '', 0_int64, answer, range='bytes=10-11')
        call check(answer%status == 416, 'a part behind the end')
        call ask(s, 'GET /value/../../secret', '', 0_int64, answer)
        call check(answer%status == 404, 'no path instead of a hash')
        call ask(s, 'DELETE /value/'//name, '', 0_int64, answer)
        call check(answer%status == 400, 'no other method')
        call ask(s, 'GET /value/'//ABSENT(2:)//'E', '', 0_int64, answer)
        call check(answer%status == 404, 'no capitals')
    end subroutine values

    subroutine choice()
        type(scheduler_t) :: s
        type(claim_t) :: claim
        character(len=64) :: large, endless, small
        character(len=*), parameter :: FIXED = WISH//'fixed'//LF
        call open(s)
        call add(s, 'large', task_limits_t(wall=1, memory=1000001), large)
        call add(s, 'endless', task_limits_t(), endless)
        call add(s, 'small', task_limits_t(wall=50, memory=1000000), small)
        call take(s, 'worker 1'//LF//'system riscv64-linux'//LF//'memory 9000000'//LF, 0_int64, claim)
        call check(claim%kind == CLAIM_WAIT, 'nothing for this system')
        call take(s, FIXED, 0_int64, claim)
        call check(claim%key == small, 'a fixed worker needs a limit of time')
        call check(claim%lease == 60000050, 'and gets its whole time')
        call take(s, WISH, 0_int64, claim)
        call check(claim%key == endless, 'the first one that fits')
        call take(s, WISH, 0_int64, claim)
        call check(claim%kind == CLAIM_WAIT, 'the other one is too large')
        call take(s, 'worker 1'//LF//'system arm64-macos'//LF//'system x86_64-linux'//LF//'memory 1000001'//LF, &
            0_int64, claim)
        call check(claim%key == large, 'a worker with two systems and more memory')
    end subroutine choice

    subroutine late_workers()
        type(scheduler_t) :: s
        type(claim_t) :: first, other
        type(http_message_t) :: answer
        type(ended_task_t) :: ended
        character(len=64) :: key
        integer :: code
        call open(s)
        call add(s, 'late', task_limits_t(), key)
        call take(s, WISH, 0_int64, first, 'w1')
        call ask(s, 'POST /claim/'//first%id, '', 50*SECOND, answer)
        call test_assert_equal_str(suite, 'lease 60000000'//LF, answer%body, 'an extension')
        call take(s, WISH, 109*SECOND, other, 'w2')
        call check(other%kind == CLAIM_WAIT, 'it holds after the first end')
        call take(s, WISH, 111*SECOND, other, 'w2')
        call check(other%key == key .and. other%id /= first%id, 'then another worker gets the task')
        call ask(s, 'POST /claim/'//first%id, '', 112*SECOND, answer)
        call test_assert_equal_str(suite, 'stop'//LF, answer%body, 'and the first one is stopped')
        call ask(s, 'POST /claim/'//first%id//'0', '', 112*SECOND, answer)
        call check(answer%status == 404, 'no such claim')
        call send_result(s, first, 'x', 113*SECOND, code)
        call check(code == 200, 'its late result still counts')
        call check(scheduler_next_ended(s, ended), 'the task has ended')
        call ask(s, 'POST /claim/'//other%id, '', 114*SECOND, answer)
        call test_assert_equal_str(suite, 'stop'//LF, answer%body, 'the second one is not needed any more')
        call scheduler_expire(s, 1000*SECOND)
        call check(.not. scheduler_next_ended(s, ended) .and. scheduler_open_tasks(s) == 0, 'nothing more happens')
    end subroutine late_workers

    subroutine failures()
        type(scheduler_t) :: s
        type(claim_t) :: claim
        type(http_message_t) :: answer
        type(ended_task_t) :: ended
        character(len=64) :: key
        integer :: code
        character(len=*), parameter :: BROKEN = 'ended failure 6 broken'//LF
        call open(s)
        call add(s, 'fails', task_limits_t(), key)
        call take(s, WISH, 0_int64, claim, 'w1')
        call ask(s, 'POST /result', report_of(claim, BROKEN), 0_int64, answer)
        call check(answer%status == 200, 'a failure')
        call take(s, WISH, SECOND, claim, 'w1')
        call check(claim%kind == CLAIM_WAIT, 'others first')
        call take(s, WISH, SECOND, claim, 'w2')
        call check(claim%key == key, 'the other one')
        call ask(s, 'POST /result', report_of(claim, BROKEN), SECOND, answer)
        call ask(s, 'POST /result', report_of(claim, BROKEN), SECOND, answer)
        call take(s, WISH, 20*SECOND, claim, 'w2')
        call check(claim%key == key, 'the same one after a while')
        call check(.not. scheduler_next_ended(s, ended), 'two failures are not the end')
        call scheduler_expire(s, 200*SECOND)
        call check(scheduler_next_ended(s, ended), 'the third one is')
        call check(ended%report%ended == ENDED_FAILURE .and. ended%attempts == 3, 'without a result')
        call take(s, WISH, 300*SECOND, claim, 'w3')
        call check(claim%kind == CLAIM_WAIT, 'nobody gets it again')
        call add(s, 'grows', task_limits_t(memory=10), key)
        call take(s, WISH, 300*SECOND, claim)
        call ask(s, 'POST /result', report_of(claim, 'ended limit memory'//LF), 300*SECOND, answer)
        call check(scheduler_next_ended(s, ended), 'a limit ends a task at once')
        call check(ended%report%ended == ENDED_LIMIT .and. ended%report%text == 'memory', 'and is named')
        call add(s, 'grows', task_limits_t(memory=20), key)
        call take(s, WISH, 300*SECOND, claim)
        call check(claim%key == key .and. claim%limits%memory == 20, 'it runs again with a larger one')
        call send_result(s, claim, 'grown', 300*SECOND, code)
        call check(scheduler_next_ended(s, ended), 'and ends')
        call add(s, 'grows', task_limits_t(memory=20), key)
        call add(s, 'grows', task_limits_t(memory=20), key)
        call check(scheduler_next_ended(s, ended), 'a known result comes at once')
        call check(ended%report%ended == ENDED_RESULT .and. scheduler_open_tasks(s) == 0, 'without another run')
        call check(.not. scheduler_next_ended(s, ended), 'and once')
    end subroutine failures

    subroutine two_results()
        type(scheduler_t) :: s
        type(claim_t) :: first, other
        type(ended_task_t) :: ended
        character(len=64) :: key
        integer :: code
        call open(s)
        call add(s, 'chance', task_limits_t(), key)
        call take(s, WISH, 0_int64, first, 'w1')
        call take(s, WISH, 61*SECOND, other, 'w2')
        call send_result(s, other, 'x', 62*SECOND, code)
        call send_result(s, first, 'y', 63*SECOND, code)
        call check(code == 200, 'a second result is taken')
        call check(scheduler_next_ended(s, ended), 'but the task ends once')
        call check(.not. ended%is_repeatable .and. ended%report%text == result_of(key, 'x'), &
            'with the first result, marked as not repeatable')
        call check(.not. scheduler_next_ended(s, ended), 'only once')
    end subroutine two_results

    subroutine checks()
        type(scheduler_t) :: s
        type(http_message_t) :: request, answer
        character(len=32) :: key
        character(len=64) :: check_word
        integer :: i
        do i = 1, 32
            key(i:i) = achar(i - 1)
        end do
        call open(s)
        call scheduler_admit(s, 'w1', key(:31), status)
        call check(.not. status%ok(), 'a short key')
        call scheduler_admit(s, 'w1', key, status)
        call check(status%ok(), 'admit a worker')
        call scheduler_admit(s, 'w1', key, status)
        call check(.not. status%ok(), 'the same name')
        call ask(s, 'POST /claim', WISH, 0_int64, answer)
        call check(answer%status == 401 .and. len(answer%body) == 0, 'no request without a check')
        call signed('w1', '7', '5f1ac8e4d33a5b0f33e32fa7b3ea2ca8f1eed3a9c30fd2a5b0e4fb8ab0c0a0aa', request)
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 401, 'a wrong check')
        check_word = request_check(key, 'POST /claim', 'w1', 7_int64, WISH)
        call signed('w1', '7', check_word, request)
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 200, 'a right one')
        call test_assert_equal_str(suite, reply_check(key, check_word, 200, answer%body), &
            answer%header('Fortsched-Check'), 'the answer has one too')
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 401, 'the same request again')
        call signed('w1', '6', request_check(key, 'POST /claim', 'w1', 6_int64, WISH), request)
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 401, 'an older one')
        call signed('w2', '8', request_check(key, 'POST /claim', 'w2', 8_int64, WISH), request)
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 401, 'an unknown worker')
        call signed('w1', '8', request_check(key, 'POST /claim', 'w1', 8_int64, WISH), request)
        request%target = '/result'
        call scheduler_answer(s, request, 0_int64, answer)
        call check(answer%status == 401, 'the check of another path')
        check_word = request_check(key, 'PUT /value/'//sha256_string(WISH), 'w1', 9_int64, WISH)
        call signed('w1', '9', check_word, request)
        request%method = 'PUT'
        request%target = '/value/'//sha256_string(WISH)
        call scheduler_answer(s, request, 0_int64, answer)
        call test_assert_equal_str(suite, reply_check(key, check_word, 200, ''), answer%header('Fortsched-Check'), &
            'a value that arrives is acknowledged with a check')
    end subroutine checks

    subroutine signed(worker, number, check_word, request)
        character(len=*), intent(in) :: worker, number, check_word
        type(http_message_t), intent(out) :: request
        request%method = 'POST'
        request%target = '/claim'
        request%body = WISH
        call request%names%push('fortsched-worker')
        call request%values%push(worker)
        call request%names%push('fortsched-number')
        call request%values%push(number)
        call request%names%push('fortsched-check')
        call request%values%push(check_word)
    end subroutine signed

    subroutine over_the_network()
        type(task_server_t) :: server, open_one
        type(connection_t) :: connection
        type(ended_task_t) :: ended
        character(len=64) :: key
        character(len=:), allocatable :: got, id, output
        logical :: found
        call task_server_open(open_one, root, status, address='')
        call check(status%ok(), 'a server for others')
        call task_server_wait(open_one, ended, found, status, 0_int64)
        call check(.not. status%ok(), 'does not work without admitted workers')
        call task_server_close(open_one, status)

        call task_server_open(server, root, status)
        call check(status%ok() .and. server%port > 0, 'a server')
        call task_server_wait(server, ended, found, status)
        call check(status%ok() .and. .not. found, 'without tasks there is nothing to wait for')
        call task_server_add(server, named('net'), task_limits_t(), key, status)
        call network_connect(connection, '127.0.0.1', server%port, status, 5*SECOND)
        ! two requests in one piece, the other one cut
        call network_send(connection, 'POST /claim HTTP/1.1'//CR//'Host: x'//CR//'Content-Length: '// &
            str(len(WISH))//CR//CR//WISH//'PUT /value/'//sha256_string('output')//' HTTP/1.1'//CR// &
            'Expect: 100-continue'//CR//'Content-Length: 6'//CR//CR, status)
        call exchange(server, connection, 'HTTP/1.1 100 Continue'//CR//CR, got)
        call check(starts_with(got, 'HTTP/1.1 200 OK'//CR), 'the claim')
        call check(index(got, LF//'key '//key//LF) > 0, 'with the task')
        call check(index(got, 'HTTP/1.1 100 Continue'//CR//CR) > 0, 'the value may come')
        id = got(index(got, LF//'id ') + 4:)
        id = id(:index(id, LF) - 1)
        call network_send(connection, 'output', status)
        call exchange(server, connection, CR//CR, got)
        call check(starts_with(got, 'HTTP/1.1 200 OK'//CR), 'the value is taken')
        output = result_of(key, 'output')
        got = 'report 1'//LF//'id '//id//LF//'wall 1'//LF//'processor 1'//LF//'memory 1'//LF//'ended result'//LF// &
            'result '//str(len(output))//LF//output
        call network_send(connection, 'POST /result HTTP/1.1'//CR//'Connection: close'//CR//'Content-Length: '// &
            str(len(got))//CR//CR//got, status)
        call task_server_wait(server, ended, found, status, 5*SECOND)
        call check(found .and. ended%key == key, 'the task has ended')
        call test_assert_equal_str(suite, output, ended%report%text, 'with its result')
        call task_server_wait(server, ended, found, status, SECOND/5)
        call check(.not. found .and. status%ok(), 'no other one')
        call network_receive(connection, got, status, 5*SECOND)
        call check(starts_with(got, 'HTTP/1.1 200 OK'//CR) .and. index(got, CR//'Connection: close'//CR) > 0, &
            'the last answer')
        call network_receive(connection, got, status, 5*SECOND)
        call check(status%ok() .and. len(got) == 0, 'then the server hangs up')
        call network_close(connection, status)

        call network_connect(connection, '127.0.0.1', server%port, status, 5*SECOND)
        call network_send(connection, 'nonsense'//CR//CR, status)
        call exchange(server, connection, CR//CR, got)
        call check(starts_with(got, 'HTTP/1.1 400 '), 'nonsense is refused')
        call network_close(connection, status)
        call task_server_close(server, status)
    end subroutine over_the_network

    subroutine exchange(server, connection, ending, got)
        !! Lets the server work until an answer ends like this.
        type(task_server_t), intent(inout) :: server
        type(connection_t), intent(in) :: connection
        character(len=*), intent(in) :: ending
        character(len=:), allocatable, intent(out) :: got
        type(ended_task_t) :: ended
        character(len=:), allocatable :: part
        integer :: i
        logical :: found
        got = ''
        do i = 1, 100
            call task_server_wait(server, ended, found, status, SECOND/100)
            call network_receive(connection, part, status, SECOND/100)
            got = got//part
            if (len(got) < len(ending)) cycle
            if (got(len(got) - len(ending) + 1:) == ending) exit
        end do
    end subroutine exchange

end program test_scheduler
