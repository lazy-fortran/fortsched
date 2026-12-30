module late_lease
    !! Takes the place of the system's lock. The second lock is the one under
    !! which objects are removed. Just before it another program gets a lease.
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    character(len=:), allocatable, public, save :: file, line, new_tree
    integer, public, save :: locks = 0
    integer(c_int), parameter :: LOCK_EX = 2

contains

    integer(c_int) function flock(fd, operation) bind(C, name='flock')
        integer(c_int), value :: fd, operation
        integer :: unit

        flock = merge(0_c_int, -1_c_int, fd >= 0)
        if (iand(operation, LOCK_EX) == 0) return
        locks = locks + 1
        if (locks /= 2) return
        open (newunit=unit, file=file, status='replace', action='write')
        write (unit, '(a)') 'fxleases2|2', line
        close (unit)
        if (.not. allocated(new_tree)) return
        open (newunit=unit, file=new_tree, status='replace', action='write')
        close (unit)
    end function flock

end module late_lease

program test_store_evict_lease
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_system, only: file_exists, file_write_all, folder_create, &
        folder_create_temporary, folder_remove_tree
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, &
        test_suite_exit
    use fortsched_immutable_store, only: immutable_store_t, immutable_store_blob_path, &
        immutable_store_init, immutable_store_put_blob, immutable_store_tree_path
    use fortsched_store_evict, only: store_evict, evict_limits_t, evict_stats_t, EVICT_OK
    use late_lease, only: file, line, locks, new_tree
    implicit none
    type(test_suite_t) :: suite
    type(immutable_store_t) :: store
    type(evict_limits_t) :: limits
    type(evict_stats_t) :: stats
    type(status_t) :: status
    character(len=:), allocatable :: root, tree
    character(len=64) :: kept, other
    integer :: code

    call test_suite_init(suite, 'store_evict_lease')
    call folder_create_temporary('fx-late-lease', root, status)
    call immutable_store_init(store, root//'/store', code)
    call folder_create(store%root_dir//'/.fx-metadata', status)
    file = store%root_dir//'/.fx-metadata/leases'
    limits%most = 0

    call put('needed', kept)
    call put('not needed', other)
    line = 'P|P1|writer|start|store|blob|'//kept
    call store_evict(store%root_dir, limits, stats, code)
    call test_assert(suite, code == EVICT_OK .and. is_there(kept), 'a late lease counts')
    call test_assert(suite, .not. is_there(other), 'what nobody needs goes')

    call put('in the tree', other)
    tree = sha256_string('a tree')
    line = 'P|P1|writer|start|store|tree|'//tree
    locks = 0
    call store_evict(store%root_dir, limits, stats, code)
    call test_assert(suite, .not. is_there(other), 'a tree that is nowhere keeps nothing')

    ! The tree comes after the objects are listed, so what it needs is not known.
    call put('in the tree', other)
    new_tree = trim(immutable_store_tree_path(store, tree))
    call folder_create(new_tree(:len(new_tree) - 65), status)
    locks = 0
    call store_evict(store%root_dir, limits, stats, code)
    call test_assert(suite, code == EVICT_OK .and. is_there(other), 'a late tree keeps all')

    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine put(text, id)
        character(len=*), intent(in) :: text
        character(len=64), intent(out) :: id
        call file_write_all(root//'/source', text, status)
        call immutable_store_put_blob(store, root//'/source', id, code)
        call test_assert(suite, code == 0 .and. is_there(id), 'fixture is stored')
    end subroutine put

    logical function is_there(id)
        character(len=*), intent(in) :: id
        is_there = file_exists(trim(immutable_store_blob_path(store, id)))
    end function is_there

end program test_store_evict_lease
