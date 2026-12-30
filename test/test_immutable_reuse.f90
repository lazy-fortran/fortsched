program test_immutable_reuse
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_suite_summary, test_suite_exit
    use fortsched_proc, only: proc_pid
    use fortsched_test_fs, only: fortsched_test_temp_root, fortsched_test_remove_tree
    use fortsched_immutable_store, only: immutable_store_t, immutable_lease_t, &
        IMMUTABLE_OK, IMMUTABLE_CORRUPT, immutable_store_init, &
        immutable_store_put_blob, immutable_store_blob_path, &
        immutable_store_file_info, immutable_store_publication_lease_acquire, &
        immutable_store_lease_release, immutable_store_verify_blob
    use fortsched_immutable_batch, only: immutable_batch_t, immutable_batch_begin, &
        immutable_batch_put_file, immutable_batch_commit, immutable_batch_end
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_info, file_open, &
        file_set_modified, file_set_permissions, file_write_at, OPEN_READ, OPEN_WRITE
    use fortsched_store_objects, only: file_hash
    implicit none
    type(test_suite_t) :: suite
    type(immutable_store_t) :: store
    type(immutable_batch_t) :: batch
    type(immutable_lease_t) :: lease
    character(len=512, kind=c_char) :: scratch
    character(len=512) :: root, source
    character(len=64) :: id, actual
    integer(int64) :: bytes, before, after, inode
    integer :: ierr, unit
    character(len=:), allocatable :: path
    type(file_t) :: file
    type(file_info_t) :: info
    type(status_t) :: status
    logical :: hit

    call test_suite_init(suite, 'immutable_reuse')
    ierr = fortsched_test_temp_root(scratch, len(scratch))
    write (root, '(a,i0)') scratch(:index(scratch, c_null_char) - 1)//'/reuse-', proc_pid()
    call immutable_store_init(store, trim(root), ierr)
    source = trim(root)//'/source'
    open (newunit=unit, file=trim(source), status='replace')
    write (unit, '(a)') 'unchanged content'
    close (unit)
    call immutable_store_put_blob(store, trim(source), id, ierr)
    call test_assert(suite, ierr == IMMUTABLE_OK, 'fixture publishes')
    call immutable_store_publication_lease_acquire(store, 'reuse-test', &
        store%writer_start, 'leased-reuse', ['blob'], [id], lease, ierr)
    call test_assert(suite, ierr == IMMUTABLE_OK, 'publication lease acquired')
    call immutable_store_file_info(store, id, bytes, before, inode, ierr)
    call immutable_batch_begin(store, batch, ierr)
    call immutable_batch_put_file(store, batch, trim(source), id, ierr, lease)
    call test_assert(suite, ierr == IMMUTABLE_OK, 'leased existing blob reused')
    call immutable_batch_commit(store, batch, ierr)
    call test_assert(suite, ierr == IMMUTABLE_OK, 'leased reuse commits')
    call immutable_store_file_info(store, id, bytes, after, inode, ierr)
    call test_assert(suite, before == after, &
        'publication lease protects reuse without changing object timestamps')
    call immutable_batch_end(batch)

    call file_open(file, immutable_store_blob_path(store, id), OPEN_READ, status)
    call file_hash(file, actual, ierr, hit)
    call test_assert(suite, ierr == IMMUTABLE_OK .and. hit .and. actual == id, &
        'the content of an unchanged file is not read again')
    call file_close(file, status)
    path = immutable_store_blob_path(store, id)
    call file_info(path, info, status)
    call file_set_permissions(path, int(o'644'), status)
    call file_open(file, path, OPEN_WRITE, status)
    call file_write_at(file, 0_int64, 'X', 1_int64, status)
    ierr = status%code
    call file_close(file, status)
    call file_set_permissions(path, int(o'444'), status)
    call file_set_modified(path, info%modified, status)
    ierr = ierr + status%code
    call test_assert(suite, ierr == 0, 'same-size corruption restores the old mtime')
    call immutable_store_verify_blob(store, id, ierr)
    call test_assert(suite, ierr == IMMUTABLE_CORRUPT, &
        'ctime change invalidates a previously verified blob')
    call immutable_store_lease_release(store, lease, ierr)
    call test_assert(suite, ierr == IMMUTABLE_OK, 'publication lease released')
    ierr = fortsched_test_remove_tree(trim(root))
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_immutable_reuse
