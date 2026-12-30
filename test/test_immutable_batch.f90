module sync_order
    !! Takes the place of the system calls that make files permanent and rename
    !! them, and notes their order. Nothing is made permanent, or it fails if
    !! the test wants that.
    use, intrinsic :: iso_c_binding, only: c_int, c_ptr
    implicit none
    private
    public :: sync_order_start

    integer, public, save :: disk_syncs = 0, file_syncs = 0, names_given = 0
    !! Names given before anything was made permanent.
    integer, public, save :: names_too_early = 0
    logical, save :: fails = .false.

    interface
        integer(c_int) function c_rename(from, to) bind(C, name='rename')
            import :: c_int, c_ptr
            type(c_ptr), value :: from, to
        end function c_rename
    end interface

contains

    subroutine sync_order_start(failing)
        logical, intent(in) :: failing

        disk_syncs = 0
        file_syncs = 0
        names_given = 0
        names_too_early = 0
        fails = failing
    end subroutine sync_order_start

    integer(c_int) function syncfs(fd) bind(C, name='syncfs')
        integer(c_int), value :: fd

        disk_syncs = disk_syncs + 1
        syncfs = merge(-1_c_int, 0_c_int, fails .or. fd < 0)
    end function syncfs

    integer(c_int) function fsync(fd) bind(C, name='fsync')
        integer(c_int), value :: fd

        file_syncs = file_syncs + 1
        fsync = merge(-1_c_int, 0_c_int, fails .or. fd < 0)
    end function fsync

    !! The names of the store are absolute, so the folders do not matter.
    integer(c_int) function renameat(from_folder, from, to_folder, to) bind(C, name='renameat')
        integer(c_int), value :: from_folder, to_folder
        type(c_ptr), value :: from, to

        names_given = names_given + 1
        if (disk_syncs + file_syncs == 0) names_too_early = names_too_early + 1
        renameat = c_rename(from, to)
        if (from_folder == to_folder) return
        renameat = -1
    end function renameat

end module sync_order

! Storing many blobs at once: how often something is made permanent and that
! names come after it, right content, and refusal of changed inputs.
program test_immutable_batch
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use fortstd_system, only: system_can, CAN_SYNC_DISK
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_suite_summary, test_suite_exit
    use fortsched_proc, only: proc_pid
    use fortstd_hash, only: sha256_string
    use fortsched_test_fs, only: fortsched_test_temp_root, fortsched_test_remove_tree
    use fortsched_immutable_store, only: immutable_store_t, IMMUTABLE_OK, &
        IMMUTABLE_INVALID, IMMUTABLE_BLOB, immutable_tree_entry_t, &
        immutable_store_init, immutable_store_verify_blob
    use fortsched_immutable_tree, only: immutable_store_put_tree, &
        immutable_store_verify_tree
    use fortsched_immutable_batch, only: immutable_batch_t, immutable_batch_begin, &
        immutable_batch_put_file, immutable_batch_commit, immutable_batch_end, &
        immutable_batch_covers
    use sync_order, only: sync_order_start, disk_syncs, file_syncs, names_given, &
        names_too_early
    implicit none
    type(test_suite_t) :: suite
    character(len=512) :: root
    character(len=512, kind=c_char) :: scratch
    integer :: end_path, ierr

    call test_suite_init(suite, 'immutable_batch')
    scratch = c_null_char
    ierr = fortsched_test_temp_root(scratch, len(scratch))
    end_path = index(scratch, c_null_char)
    if (end_path <= 1) stop 20
    write (root, '(a,i0)') scratch(1:end_path - 1)//'/fx-batch-', proc_pid()
    ierr = fortsched_test_remove_tree(trim(root))

    call check_barrier_count()
    call check_failed_barrier()
    call check_public_batch()
    ierr = fortsched_test_remove_tree(trim(root))
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine write_text(path, text)
        character(len=*), intent(in) :: path, text
        integer :: unit

        open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='replace', action='write')
        write (unit) text
        close (unit)
    end subroutine write_text

    function payload(label, i) result(text)
        character(len=*), intent(in) :: label
        integer, intent(in) :: i
        character(len=:), allocatable :: text
        character(len=32) :: number

        write (number, '(i0)') i
        text = label//' payload '//trim(number)//repeat('x', 3 * i)
    end function payload

    !! Stores n blobs in one batch.
    subroutine observed_batch(store, label, n, failing, code)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: label
        integer, intent(in) :: n
        logical, intent(in) :: failing
        integer, intent(out) :: code
        type(immutable_batch_t) :: batch
        character(len=512) :: source
        integer :: i

        call sync_order_start(failing=.false.)
        call immutable_batch_begin(store, batch, code)
        do i = 1, n
            if (code /= IMMUTABLE_OK) return
            write (source, '(a,a,i0)') trim(root), '/input-', i
            call write_text(trim(source), payload(label, i))
            call immutable_batch_put_file(store, batch, trim(source), &
                sha256_string(payload(label, i)), code)
        end do
        call test_assert_equal_int(suite, 0, names_given, 'no name before the commit')
        ! new folders of the store are made permanent too, which is not counted
        if (system_can(CAN_SYNC_DISK)) call sync_order_start(failing)
        call immutable_batch_commit(store, batch, code)
        call immutable_batch_end(batch)
    end subroutine observed_batch

    subroutine check_barrier_count()
        type(immutable_store_t) :: store
        integer :: code, status, i

        call immutable_store_init(store, trim(root)//'/count-store', ierr)
        call test_assert(suite, ierr == IMMUTABLE_OK, 'count store initializes')
        call observed_batch(store, 'small', 4, .false., code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'small batch commits')
        call test_assert_equal_int(suite, 0, names_too_early, 'content is permanent before its name')
        call observed_batch(store, 'large', 96, .false., code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'large batch commits')
        call test_assert_equal_int(suite, 96, names_given, 'every blob gets its name once')
        call test_assert_equal_int(suite, 0, names_too_early, 'content is permanent before its name')
        if (system_can(CAN_SYNC_DISK)) then
            call test_assert_equal_int(suite, 2, disk_syncs, &
                'the disk is made permanent once for the content and once for the names')
            call test_assert_equal_int(suite, 0, file_syncs, 'no file by itself')
        else
            call test_assert(suite, file_syncs >= 96, 'every file is made permanent')
        end if
        do i = 1, 96
            call immutable_store_verify_blob(store, &
                sha256_string(payload('large', i)), status)
            call test_assert(suite, status == IMMUTABLE_OK, &
                'published batch blob verifies')
        end do
    end subroutine check_barrier_count

    subroutine check_failed_barrier()
        type(immutable_store_t) :: store
        integer :: code, status

        if (.not. system_can(CAN_SYNC_DISK)) return
        call immutable_store_init(store, trim(root)//'/failed-store', ierr)
        call observed_batch(store, 'failed', 8, .true., code)
        call sync_order_start(failing=.false.)
        call test_assert(suite, code /= IMMUTABLE_OK, 'the commit fails if the disk does')
        call immutable_store_verify_blob(store, sha256_string(payload('failed', 1)), status)
        call test_assert(suite, status /= IMMUTABLE_OK, 'and gives no name')
    end subroutine check_failed_barrier

    subroutine check_public_batch()
        type(immutable_store_t) :: store
        type(immutable_batch_t) :: batch
        type(immutable_tree_entry_t) :: entries(3)
        character(len=64) :: ids(3), tree_id
        character(len=512) :: path
        integer :: i, status

        call immutable_store_init(store, trim(root)//'/public-store', ierr)
        call immutable_batch_begin(store, batch, ierr)
        call test_assert(suite, ierr == IMMUTABLE_OK, 'batch begins')
        do i = 1, 3
            write (path, '(a,a,i0)') trim(root), '/public-', i
            call write_text(trim(path), payload('public', i))
            ids(i) = sha256_string(payload('public', i))
            call immutable_batch_put_file(store, batch, trim(path), ids(i), status)
            call test_assert(suite, status == IMMUTABLE_OK, 'batch stages input')
        end do
        call immutable_batch_put_file(store, batch, trim(path), ids(3), status)
        call test_assert(suite, status == IMMUTABLE_OK, 'duplicate id is reused')
        call immutable_batch_put_file(store, batch, trim(path), &
            sha256_string('different bytes'), status)
        call test_assert(suite, status == IMMUTABLE_INVALID, &
            'bytes that differ from the expected id are rejected')
        call immutable_store_verify_blob(store, ids(1), status)
        call test_assert(suite, status /= IMMUTABLE_OK, 'a blob is not there before the commit')
        call test_assert(suite, .not. immutable_batch_covers(batch, ids(1)), &
            'uncommitted batch vouches for nothing')
        call immutable_batch_commit(store, batch, status)
        call test_assert(suite, status == IMMUTABLE_OK, 'batch commits')
        do i = 1, 3
            call immutable_store_verify_blob(store, ids(i), status)
            call test_assert(suite, status == IMMUTABLE_OK, 'committed blob verifies')
            entries(i)%path = ids(i)
            entries(i)%role = 'input'
            entries(i)%object_id = ids(i)
            entries(i)%mode = 420
            entries(i)%kind = IMMUTABLE_BLOB
        end do
        call immutable_store_put_tree(store, entries, tree_id, status, batch)
        call test_assert(suite, status == IMMUTABLE_OK, 'tree over batch publishes')
        call immutable_store_verify_tree(store, tree_id, status)
        call test_assert(suite, status == IMMUTABLE_OK, 'tree graph verifies in full')
        call immutable_batch_end(batch)

        ! An abandoned batch leaves no object and no staging behind.
        call immutable_batch_begin(store, batch, ierr)
        write (path, '(a,a)') trim(root), '/abandoned'
        call write_text(trim(path), 'abandoned payload')
        call immutable_batch_put_file(store, batch, trim(path), &
            sha256_string('abandoned payload'), status)
        call test_assert(suite, status == IMMUTABLE_OK, 'abandoned input stages')
        call immutable_batch_end(batch)
        call immutable_store_verify_blob(store, sha256_string('abandoned payload'), &
            status)
        call test_assert(suite, status /= IMMUTABLE_OK, 'a batch without commit stores nothing')
    end subroutine check_public_batch

end program test_immutable_batch
