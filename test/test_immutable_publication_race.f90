program test_immutable_publication_race
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_suite_summary, test_suite_exit
    use fortsched_proc, only: proc_pid
    use fortsched_path, only: path_dirname
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, starts_with
    use fortstd_system, only: file_info_t, file_info, file_write_all, folder_list, link_create, &
        name_rename, KIND_FILE
    use fortsched_immutable_store, only: immutable_store_t, immutable_tree_entry_t, &
        immutable_store_init, immutable_store_put_blob, immutable_store_verify_blob, &
        immutable_store_blob_path, immutable_store_tree_path, &
        IMMUTABLE_OK, IMMUTABLE_BLOB, IMMUTABLE_CORRUPT
    use fortsched_immutable_tree, only: immutable_store_put_tree, immutable_store_verify_tree
    use fortsched_immutable_manifest, only: immutable_manifest_serialize
    use fortsched_test_fs, only: fortsched_test_temp_root, fortsched_test_mkdir_p, fortsched_test_chmod
    use fortsched_test_process, only: test_process_spawn, test_process_wait_once, &
        test_process_signal, test_process_sleep_ms, test_hold_fsync
    implicit none
    character(len=*), parameter :: PAYLOAD = 'captured publication payload'
    type(test_suite_t) :: suite
    character(len=512) :: root, argument
    character(len=512, kind=c_char) :: scratch
    integer(c_int) :: status
    integer :: kind, attack, trial, end_path

    call get_command_argument(1, argument)
    if (trim(argument) == '--publish-worker') then
        call run_worker()
        stop 0
    end if
    call test_suite_init(suite, 'immutable_publication')
    scratch = c_null_char
    status = int(fortsched_test_temp_root(scratch, 512))
    call test_assert_equal_int(suite, 0, int(status), 'physical system scratch resolves')
    end_path = index(scratch, c_null_char)
    if (end_path <= 1) stop 20
    write (root, '(a,i0)') scratch(1:end_path - 1)//'/fx-publish42-late-', proc_pid()
    trial = 0
    do kind = 1, 2
        do attack = 1, 2
            trial = trial + 1
            call test_exchanged_stage(kind, attack, trial)
            trial = trial + 1
            call test_damaged_place(kind, attack, trial)
        end do
    end do
    call test_suite_summary(suite)
    call test_suite_exit(suite)
contains
    function number(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text
        character(len=20) :: buffer
        write (buffer, '(i0)') value
        text = trim(buffer)
    end function number

    subroutine write_text(path, text)
        character(len=*), intent(in) :: path, text
        integer :: unit, ios, closed
        open (newunit=unit, file=path, status='replace', access='stream', &
            form='unformatted', action='write', iostat=ios)
        if (ios /= 0) stop 21
        write (unit, iostat=ios) text
        close (unit, iostat=closed)
        if (ios /= 0 .or. closed /= 0) stop 22
        ios = fortsched_test_chmod(path, 420)
        if (ios /= 0) stop 33
    end subroutine write_text

    subroutine read_text(path, text, ios)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: ios
        integer :: unit, count
        text = ''
        count = -1
        inquire (file=path, size=count, iostat=ios)
        if (ios /= 0 .or. count < 0) return
        text = repeat(' ', count)
        open (newunit=unit, file=path, status='old', access='stream', &
            form='unformatted', action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, iostat=ios) text
        close (unit)
    end subroutine read_text

    subroutine fixture(base, kind, store, id, expected)
        character(len=*), intent(in) :: base
        integer, intent(in) :: kind
        type(immutable_store_t), intent(out) :: store
        character(len=64), intent(out) :: id
        character(len=:), allocatable, intent(out) :: expected
        type(immutable_tree_entry_t) :: entry(1)
        integer :: ierr
        call immutable_store_init(store, base//'/store', ierr)
        if (ierr /= IMMUTABLE_OK) stop 23
        call write_text(base//'/source', PAYLOAD)
        expected = PAYLOAD
        id = sha256_string(expected)
        if (kind == 1) return
        call immutable_store_put_blob(store, base//'/source', id, ierr)
        if (ierr /= IMMUTABLE_OK) stop 24
        entry(1) = tree_entry(id)
        expected = immutable_manifest_serialize(entry)
        id = sha256_string(expected)
    end subroutine fixture

    function tree_entry(blob) result(entry)
        character(len=*), intent(in) :: blob
        type(immutable_tree_entry_t) :: entry
        entry%path = 'payload.bin'
        entry%role = 'source'
        entry%object_id = blob
        entry%kind = IMMUTABLE_BLOB
        entry%mode = 420
    end function tree_entry

    subroutine test_exchanged_stage(kind, attack, trial)
        !! Another program exchanges the finished file just before it gets its
        !! name. Storing does not notice that. Reading does, storing again
        !! repairs it, and what the exchanged name leads to stays as it is.
        integer, intent(in) :: kind, attack, trial
        type(immutable_store_t) :: store
        type(status_t) :: status
        character(len=64) :: id
        character(len=:), allocatable :: base, expected, stage, final
        integer :: pid, child_status
        logical :: found

        base = trim(root)//'/case-'//number(trial)
        call fixture(base, kind, store, id, expected)
        call write_text(base//'/sentinel', 'OUTSIDE SENTINEL')
        final = canonical(store, kind, id)
        pid = spawn_worker(base, kind)
        call test_assert(suite, pid > 0, 'a program that stores starts')
        if (pid <= 0) return
        call wait_marker(base//'/ready', found)
        call test_assert(suite, found, 'it waits after making the file permanent')
        call find_stage(path_dirname(final), stage)
        call test_assert(suite, len(stage) > 0, 'its file is beside the place of the object')
        if (.not. found .or. len(stage) == 0) then
            call wait_worker(pid, child_status)
            return
        end if
        call check_bytes(stage, expected, 'the file is complete before it gets its name')
        call check_no_object(final, 'the object is not there yet')
        call name_rename(stage, base//'/taken-away', status)
        call test_assert(suite, status%ok(), 'the file is taken away')
        if (attack == 1) then
            call link_create(base//'/sentinel', stage, status)
        else
            call file_write_all(stage, 'ARBITRARY SUBSTITUTED BYTES', status)
        end if
        call test_assert(suite, status%ok(), 'something else gets its name')
        call write_text(base//'/release', 'release')
        call result_after_wait(pid, base)
        call test_assert_equal_int(suite, IMMUTABLE_CORRUPT, checked(store, kind, id), &
            'reading reports the damaged object')
        call check_repair(store, base, kind, id, final, expected)
    end subroutine test_exchanged_stage

    subroutine test_damaged_place(kind, attack, trial)
        !! Whatever has the place of the object is replaced if it is not the object.
        integer, intent(in) :: kind, attack, trial
        type(immutable_store_t) :: store
        type(status_t) :: status
        character(len=64) :: id
        character(len=:), allocatable :: base, expected, final
        integer :: ierr

        base = trim(root)//'/case-'//number(trial)
        call fixture(base, kind, store, id, expected)
        call write_text(base//'/sentinel', 'OUTSIDE SENTINEL')
        final = canonical(store, kind, id)
        ierr = fortsched_test_mkdir_p(path_dirname(final))
        if (attack == 1) then
            call link_create(base//'/sentinel', final, status)
        else
            call file_write_all(final, expected(2:), status, permissions=int(o'444'))
        end if
        call test_assert(suite, status%ok(), 'the place of the object is taken')
        call test_assert_equal_int(suite, IMMUTABLE_CORRUPT, checked(store, kind, id), &
            'reading reports what is not the object')
        call check_repair(store, base, kind, id, final, expected)
    end subroutine test_damaged_place

    subroutine check_repair(store, base, kind, id, final, expected)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: base, id, final, expected
        integer, intent(in) :: kind
        type(file_info_t) :: repaired, again, outside
        type(status_t) :: status
        character(len=:), allocatable :: stage

        call retry(store, base, kind, id)
        call test_assert_equal_int(suite, IMMUTABLE_OK, checked(store, kind, id), &
            'storing again repairs the object')
        call check_bytes(final, expected, 'the repaired object has the right content')
        call file_info(final, repaired, status, follow=.false.)
        call test_assert(suite, repaired%kind == KIND_FILE .and. &
            iand(repaired%permissions, int(o'222')) == 0, 'it is a file that nobody may write')
        call retry(store, base, kind, id)
        call file_info(final, again, status, follow=.false.)
        call test_assert(suite, status%ok() .and. again%id == repaired%id, &
            'an object without damage stays')
        call check_bytes(base//'/sentinel', 'OUTSIDE SENTINEL', 'the file outside is unchanged')
        call file_info(base//'/sentinel', outside, status)
        call test_assert_equal_int(suite, int(o'644'), outside%permissions, &
            'its permissions are unchanged')
        call find_stage(path_dirname(final), stage)
        call test_assert_equal_int(suite, 0, len(stage), 'no unfinished file is left')
    end subroutine check_repair

    subroutine check_no_object(final, label)
        character(len=*), intent(in) :: final, label
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(final, info, status, follow=.false.)
        call test_assert(suite, .not. status%ok(), label)
    end subroutine check_no_object

    integer function checked(store, kind, id) result(ierr)
        type(immutable_store_t), intent(in) :: store
        integer, intent(in) :: kind
        character(len=*), intent(in) :: id

        if (kind == 1) then
            call immutable_store_verify_blob(store, id, ierr)
        else
            call immutable_store_verify_tree(store, id, ierr)
        end if
    end function checked

    subroutine find_stage(folder, path)
        character(len=*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: path
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i

        path = ''
        call folder_list(folder, names, kinds, status)
        do i = 1, names%n
            if (starts_with(names%items(i)%s, '.fx-owned-')) path = folder//'/'//names%items(i)%s
        end do
    end subroutine find_stage

    function canonical(store, kind, id) result(path)
        type(immutable_store_t), intent(in) :: store
        integer, intent(in) :: kind
        character(len=*), intent(in) :: id
        character(len=:), allocatable :: path
        path = immutable_store_blob_path(store, id)
        if (kind == 2) path = immutable_store_tree_path(store, id)
    end function canonical

    subroutine result_after_wait(pid, base)
        integer, intent(in) :: pid
        character(len=*), intent(in) :: base
        integer :: child_status
        character(len=:), allocatable :: observed
        integer :: result, ios
        call wait_worker(pid, child_status)
        call test_assert_equal_int(suite, 0, int(child_status), 'worker exits normally')
        call read_text(base//'/result', observed, ios)
        if (ios == 0) read (observed, *, iostat=ios) result
        call test_assert_equal_int(suite, 0, ios, 'worker reports the actual library status')
        if (ios /= 0) return
        call test_assert_equal_int(suite, IMMUTABLE_OK, result, 'storing reports success')
    end subroutine result_after_wait

    subroutine check_bytes(path, expected, label)
        character(len=*), intent(in) :: path, expected, label
        character(len=:), allocatable :: observed
        integer :: ios
        call read_text(path, observed, ios)
        call test_assert(suite, ios == 0 .and. observed == expected, label)
    end subroutine check_bytes

    subroutine retry(store, base, kind, expected_id)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: base, expected_id
        integer, intent(in) :: kind
        type(immutable_tree_entry_t) :: entry(1)
        character(len=64) :: id
        integer :: ierr
        if (kind == 1) then
            call immutable_store_put_blob(store, base//'/source', id, ierr)
        else
            entry(1) = tree_entry(sha256_string(PAYLOAD))
            call immutable_store_put_tree(store, entry, id, ierr)
        end if
        call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'retry publishes/reuses correct object')
        call test_assert(suite, id == expected_id, 'retry returns the independently expected ID')
    end subroutine retry

    function spawn_worker(base, kind) result(pid)
        character(len=*), intent(in) :: base
        integer, intent(in) :: kind
        integer :: pid, ierr
        character(len=1024) :: executable
        character(len=1024) :: worker_args(4)
        call get_command_argument(0, executable)
        worker_args = [character(len=1024) :: trim(executable), '--publish-worker', &
            base, number(kind)]
        call test_process_spawn(worker_args, pid, ierr)
        if (ierr /= 0) pid = -1
    end function spawn_worker

    subroutine run_worker()
        type(immutable_store_t) :: store
        type(immutable_tree_entry_t) :: entry(1)
        character(len=512) :: base, argument
        character(len=:), allocatable :: expected
        character(len=64) :: id
        integer :: kind, ierr, unit
        call get_command_argument(2, base)
        call get_command_argument(3, argument)
        read (argument, *) kind
        call fixture(trim(base), kind, store, id, expected)
        ierr = test_hold_fsync(trim(base)//'/ready', trim(base)//'/release')
        if (ierr /= 0) stop 30
        if (kind == 1) then
            call immutable_store_put_blob(store, trim(base)//'/source', id, ierr)
        else
            entry(1) = tree_entry(sha256_string(PAYLOAD))
            call immutable_store_put_tree(store, entry, id, ierr)
        end if
        open (newunit=unit, file=trim(base)//'/result', status='replace')
        write (unit, *) ierr
        close (unit)
    end subroutine run_worker

    subroutine wait_marker(path, found)
        character(len=*), intent(in) :: path
        logical, intent(out) :: found
        integer :: i
        found = .false.
        do i = 1, 1000
            inquire (file=path, exist=found)
            if (found) return
            call test_process_sleep_ms(10)
        end do
    end subroutine wait_marker

    subroutine wait_worker(pid, status)
        integer, intent(in) :: pid
        integer, intent(out) :: status
        integer :: i
        integer :: state, signal_err
        do i = 1, 1000
            call test_process_wait_once(pid, status, state)
            if (state == 1) return
            if (state < 0) exit
            call test_process_sleep_ms(10)
        end do
        call test_process_signal(pid, 9, signal_err)
        do i = 1, 500
            call test_process_wait_once(pid, status, state)
            if (state == 1) return
            if (state < 0) exit
            call test_process_sleep_ms(10)
        end do
        status = 999_c_int
    end subroutine wait_worker
end program test_immutable_publication_race
