program test_action_files
    !! Records replaced in one step, their time of last use, locks, and the
    !! sweep that goes on where the last one stopped.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_info, file_remove, &
        file_set_modified, file_write_all, folder_create, folder_create_temporary, &
        folder_list, folder_remove_tree, link_create, time_now
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_assert_equal_str, test_suite_summary, &
        test_suite_exit
    use fx_action_files
    use fx_store_files, only: store_folder, store_set_durable
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=*), parameter :: KEY = '0a'//repeat('1', 62)
    type(test_suite_t) :: suite
    type(status_t) :: status
    character(len=:), allocatable :: root, text
    integer :: code

    call test_suite_init(suite, 'fx_action_files')
    call folder_create_temporary('fx-action-files', root, status)
    call check_records()
    call check_last_use()
    call check_locks()
    call check_cursor()
    call check_sweep()
    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check_records()
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)

        call record_read(root, KEY, text, code, used=.true.)
        call test_assert_equal_int(suite, RECORD_MISSING, code, 'no record yet')
        call record_age(root, KEY, 0_int64, code)
        call test_assert_equal_int(suite, RECORD_MISSING, code, 'no age without a record')
        call record_write(root, KEY, 'first', code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the first record is written')
        call record_write(root, KEY, 'second'//achar(10), code)
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the record is read')
        call test_assert_equal_str(suite, 'second'//achar(10), text, &
            'the second record replaced the first')
        call folder_list(root//'/actions/sha256/0a', names, kinds, status)
        call test_assert_equal_int(suite, 1, names%n, 'only the record remains')

        call record_write(root, 'short', 'x', code)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'a short key is refused')
        call record_write(root, '../'//KEY(1:61), 'x', code)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'a path is no key')

        call file_write_all(path(KEY), repeat('x', 512), status)
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert_equal_int(suite, 512, len(text), 'the longest record is read')
        call file_write_all(path(KEY), repeat('x', 513), status)
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'a longer one is an error')

        call record_remove(root, KEY, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the record is removed')
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert_equal_int(suite, RECORD_MISSING, code, 'then it is missing')
        call record_remove(root, KEY, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'removing it again is no error')

        call file_write_all(root//'/elsewhere', 'other', status)
        call link_create(root//'/elsewhere', path(KEY), status)
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'a link is no record')
        call record_age(root, KEY, 0_int64, code)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'a link has no age')
        call file_remove(path(KEY), status)

        call store_folder(root//'/elsewhere/below', status)
        call test_assert(suite, .not. status%ok(), 'no folder below a file')
        call store_folder(root//'/elsewhere', status)
        call test_assert(suite, .not. status%ok(), 'a file is no folder')
    end subroutine check_records

    subroutine check_last_use()
        call record_set_touch_interval(100_int64)
        call record_write(root, KEY, 'used', code)

        call make_older(90)
        call record_read(root, KEY, text, code, used=.true.)
        call test_assert(suite, age() >= 90, 'a recent use is not recorded again')
        call make_older(110)
        call record_read(root, KEY, text, code, used=.false.)
        call test_assert(suite, age() >= 110, 'a look is no use')
        call record_age(root, KEY, 110_int64, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the record is old enough')
        call record_age(root, KEY, 200_int64, code)
        call test_assert_equal_int(suite, RECORD_YOUNG, code, 'the record is too young')
        call record_read(root, KEY, text, code, used=.true.)
        call test_assert(suite, age() < 60, 'the use after the interval is recorded')
        call record_age(root, KEY, 60_int64, code)
        call test_assert_equal_int(suite, RECORD_YOUNG, code, 'the used record is young')
        call make_older(-500)
        call record_age(root, KEY, 0_int64, code)
        call test_assert_equal_int(suite, RECORD_YOUNG, code, &
            'a record from the future is young')
    end subroutine check_last_use

    subroutine check_locks()
        type(file_t) :: first, second

        call record_lock(root, KEY, first, code, wait=.true.)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the lock is free')
        call record_lock(root, KEY, second, code, wait=.false.)
        call test_assert_equal_int(suite, RECORD_BUSY, code, 'the lock is taken')
        call record_lock(root, 'ff'//KEY(3:), second, code, wait=.false.)
        call test_assert_equal_int(suite, RECORD_OK, code, 'another record is free')
        call record_unlock(second, code)
        call record_unlock(first, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the lock is released')
        call record_lock(root, KEY, second, code, wait=.false.)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the lock is free again')
        call record_unlock(second, code)
    end subroutine check_locks

    subroutine check_cursor()
        type(sweep_t) :: sweep, again

        call sweep_load(root, sweep, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'a new store has no cursor')
        call test_assert_equal_int(suite, 0, sweep%shard, 'it starts at shard 0')
        call folder_create(root//'/.fx-metadata', status)
        sweep = sweep_t(shard=255, offset=3, last_scan=1234567890123_int64, last_gc=7)
        call sweep_save(root, sweep, code)
        call test_assert_equal_int(suite, RECORD_OK, code, 'the cursor is saved')
        call read_text(root//'/.fx-metadata/action-maintenance.cursor')
        call test_assert_equal_str(suite, 'FXMAINT1 255 3 1234567890123 7'//achar(10), &
            text, 'fx versions share the format of the cursor')
        call sweep_load(root, again, code)
        call test_assert(suite, again%shard == 255 .and. again%offset == 3 .and. &
            again%last_scan == 1234567890123_int64 .and. again%last_gc == 7, &
            'the cursor is loaded')
        sweep%shard = 256
        call sweep_save(root, sweep, code)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'shard 256 is refused')
        call refuse('FXMAINT1 256 0 0 0'//achar(10))
        call refuse('FXMAINT1 0 -1 0 0'//achar(10))
        call refuse('FXMAINT1 0 0 0'//achar(10))
        call refuse('FXMAINT1 0 0 0 0 0'//achar(10))
        call refuse('FXMAINT1 0 0 0 0')
        call refuse('FXMAINT2 0 0 0 0'//achar(10))
        call file_remove(root//'/.fx-metadata/action-maintenance.cursor', status)
    end subroutine check_cursor

    subroutine refuse(line)
        character(len=*), intent(in) :: line
        type(sweep_t) :: sweep
        call file_write_all(root//'/.fx-metadata/action-maintenance.cursor', line, status)
        call sweep_load(root, sweep, code)
        call test_assert_equal_int(suite, RECORD_ERROR, code, 'refused: '//line)
    end subroutine refuse

    subroutine check_sweep()
        type(sweep_t) :: sweep
        character(len=64) :: found
        character(len=64), parameter :: keys(4) = [KEY, '0a'//repeat('2', 62), &
            '0b'//repeat('3', 62), 'ff'//repeat('4', 62)]
        integer :: seen(4), i, k, budget, calls

        call store_set_durable(.false.)
        call folder_remove_tree(root//'/actions', status)
        do i = 1, 4
            call record_write(root, keys(i), 'r', code)
        end do
        call file_write_all(path(keys(1))//'.lock', '', status)
        call file_write_all(root//'/actions/sha256/0b/'//keys(4), 'wrong place', status)

        budget = 100000
        seen = 0
        call sweep_load(root, sweep, code)
        do
            call sweep_next(root, sweep, budget, found, code)
            if (len_trim(found) == 0) exit
            k = findloc(keys, found, dim=1)
            if (k > 0) seen(k) = seen(k) + 1
        end do
        call test_assert(suite, all(seen == 1), 'one pass finds each record once')
        call test_assert_equal_int(suite, 100000 - 256 - 6, budget, &
            'a pass takes 1 for each of 256 shards and 6 files')

        seen = 0
        do calls = 1, 262
            budget = 1
            call sweep_load(root, sweep, code)
            call sweep_next(root, sweep, budget, found, code)
            k = findloc(keys, found, dim=1)
            if (k > 0) seen(k) = seen(k) + 1
            call sweep_save(root, sweep, code)
        end do
        call test_assert(suite, all(seen == 1), &
            '262 calls with a budget of 1 find each record once')
        call test_assert(suite, sweep%shard == 0 .and. sweep%offset == 0, &
            'then the next pass begins')
    end subroutine check_sweep

    function path(key)
        character(len=*), intent(in) :: key
        character(len=:), allocatable :: path
        path = root//'/actions/sha256/'//key(1:2)//'/'//key
    end function path

    subroutine make_older(seconds)
        integer, intent(in) :: seconds
        call file_set_modified(path(KEY), time_now() - seconds*SECOND, status)
    end subroutine make_older

    integer(int64) function age()
        type(file_info_t) :: info
        call file_info(path(KEY), info, status)
        age = (time_now() - info%modified)/SECOND
    end function age

    subroutine read_text(name)
        use fortstd_system, only: file_read_all
        character(len=*), intent(in) :: name
        call file_read_all(name, text, status)
    end subroutine read_text

end program test_action_files
