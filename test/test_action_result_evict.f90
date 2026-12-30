program test_action_result_evict
    !! Size-bounded eviction: least recently used records go first, entries
    !! used or published within the grace period and objects pinned by other
    !! lease owners survive, shared objects stay while referenced, stale
    !! staging files are reaped, and dangling records never stop a run.
    use, intrinsic :: iso_c_binding, only: c_char, c_long_long, &
        c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_suite_summary, test_suite_exit
    use fortstd_status, only: status_t
    use fortstd_system, only: file_remove
    use fortsched_proc, only: proc_pid
    use fortsched_test_time, only: set_mtime, unix_time
    use fortsched_test_fs, only: fortsched_test_mkdir_p, fortsched_test_remove_tree, fortsched_test_temp_root
    use fortsched_immutable_store, only: immutable_tree_entry_t, &
        immutable_store_blob_path, immutable_store_tree_path, IMMUTABLE_TREE
    use fortsched_immutable_tree, only: immutable_store_put_tree
    use fortsched_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_publish_files, &
        action_result_lookup, action_result_action_key, action_result_evict, &
        action_result_evict_stats_t, action_result_store_policy, &
        action_result_run_maintenance, &
        ACTION_RESULT_OK
    implicit none

    integer, parameter :: NACT = 6, PAYLOAD = 65536
    type(test_suite_t) :: suite
    type(action_result_store_t) :: store
    type(action_result_evict_stats_t) :: stats
    type(immutable_tree_entry_t), allocatable :: found(:)
    character(len=512, kind=c_char) :: scratch
    character(len=512) :: root
    character(len=64) :: blob(NACT), tree(NACT), shared_blob, found_id
    integer :: ierr, end_path, i
    integer(c_long_long) :: now
    logical :: exists

    call test_suite_init(suite, 'fortsched_action_result_evict')
    scratch = c_null_char
    ierr = fortsched_test_temp_root(scratch, 512)
    end_path = index(scratch, c_null_char)
    if (end_path <= 1) stop 20
    write (root, '(a,i0)') scratch(1:end_path - 1)//'/fx-evict-', proc_pid()
    ierr = fortsched_test_mkdir_p(trim(root))
    call test_assert_equal_int(suite, 0, ierr, 'test root is created')
    call action_result_store_init(store, trim(root)//'/store/v2', ierr)
    call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, 'store initializes')
    call action_result_store_policy(max_bytes=0_int64, grace_seconds=3600_int64, &
        interval_seconds=huge(0_int64))
    now = unix_time()

    ! Six actions with distinct 64 KiB outputs, used in order 1..6 long ago.
    do i = 1, NACT
        call publish(i, 'payload-'//achar(48 + i), blob(i), tree(i))
        call age_action(i, now - 172800_c_long_long + 60_c_long_long * i)
    end do
    ! Action 3 also shares action 6's payload under a second action key.
    call publish(7, 'payload-6', shared_blob, found_id)
    call test_assert(suite, shared_blob == blob(6), &
        'identical payload deduplicates to one blob')
    call age_action(7, now - 172800_c_long_long)

    call action_result_evict(store, stats, ierr, max_bytes=0_int64)
    call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, 'uncapped run succeeds')
    call test_assert(suite, stats%actions_retired == 0 .and. &
        stats%objects_deleted == 0, 'a zero cap evicts nothing')

    ! A read refreshes action 1's last-use stamp: it becomes most recent.
    call action_result_lookup(store, key_name(1), found, found_id, ierr)
    call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, 'old action reads')

    ! Room for about two actions' objects (64 KiB blob plus a small tree).
    call action_result_evict(store, stats, ierr, max_bytes=200000_int64)
    call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, 'capped run succeeds')
    call test_assert(suite, stats%bytes_before > 200000_int64, &
        'fixture exceeds the cap')
    call test_assert(suite, stats%bytes_after <= 160000_int64, &
        'eviction reaches the low-water mark')
    call test_assert(suite, .not. stats%over_cap, 'store ends below the cap')
    call expect_hit(1, .true., 'recently read action survives')
    call expect_hit(2, .false., 'least recently used action is retired')
    call expect_hit(3, .false., 'second least recently used action is retired')
    call expect_hit(6, .true., 'most recently used action survives')
    inquire (file=immutable_store_blob_path(store%objects, blob(2)), exist=exists)
    call test_assert(suite, .not. exists, 'retired action blob is deleted')
    inquire (file=immutable_store_tree_path(store%objects, tree(2)), exist=exists)
    call test_assert(suite, .not. exists, 'retired action tree is deleted')
    inquire (file=immutable_store_blob_path(store%objects, blob(6)), exist=exists)
    call test_assert(suite, exists, 'blob shared with a live action survives')

    call test_grace_and_pins()
    call test_stale_and_dangling()
    call test_max_age()
    call test_reused_records()
    call test_nested_and_leased()
    call test_non_durable()
    call test_deferred_maintenance()

    ierr = fortsched_test_remove_tree(trim(root))
    call test_assert_equal_int(suite, 0, ierr, 'test root is removed')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine test_grace_and_pins()
        type(action_result_store_t) :: fresh
        character(len=64) :: young_blob, young_tree, pinned_blob, pinned_tree
        character(len=64) :: old_blob, old_tree
        integer :: unit, local_err

        call action_result_store_init(fresh, trim(root)//'/grace/v2', local_err)
        store = fresh
        ! Young: just published, never aged. Pinned: old but leased by an
        ! owner other than the action store. Old: unprotected.
        call publish(11, 'young', young_blob, young_tree)
        call publish(12, 'pinned', pinned_blob, pinned_tree)
        call publish(13, 'old', old_blob, old_tree)
        call age_action(12, now - 172800_c_long_long)
        call age_action(13, now - 172800_c_long_long)
        local_err = fortsched_test_mkdir_p(trim(root)//'/grace/v2/.fx-metadata')
        open (newunit=unit, file=trim(root)//'/grace/v2/.fx-metadata/leases', &
            status='replace', action='write')
        write (unit, '(a)') 'fxleases2|7'
        write (unit, '(a)') 'R||generation-owner|start-1|generation|blob|'// &
            pinned_blob
        write (unit, '(a)') 'R||'//action_result_action_key(key_name(13))// &
            '|fx-action-v1|bound|tree|'//old_tree
        close (unit)
        call action_result_evict(store, stats, local_err, max_bytes=1_int64)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, &
            'grace run succeeds')
        call expect_hit(11, .true., 'action published within grace survives')
        call expect_hit(13, .false., 'unprotected old action is retired')
        inquire (file=immutable_store_blob_path(store%objects, pinned_blob), &
            exist=exists)
        call test_assert(suite, exists, 'object leased by another owner survives')
        inquire (file=immutable_store_tree_path(store%objects, old_tree), &
            exist=exists)
        call test_assert(suite, .not. exists, &
            'legacy action-store lease rows do not pin objects')
        call test_assert(suite, stats%over_cap, &
            'cap stays soft while protected data exceeds it')
    end subroutine test_grace_and_pins

    subroutine test_max_age()
        type(action_result_store_t) :: fresh
        character(len=64) :: stale_blob, stale_tree, recent_blob, recent_tree
        integer :: local_err

        call action_result_store_init(fresh, trim(root)//'/age/v2', local_err)
        store = fresh
        call publish(21, 'stale', stale_blob, stale_tree)
        call publish(22, 'recent', recent_blob, recent_tree)
        call age_action(21, now - 40_c_long_long * 86400_c_long_long)
        call age_action(22, now - 2_c_long_long * 86400_c_long_long)
        call action_result_store_policy(max_age_seconds=30_int64 * 86400_int64)
        call action_result_evict(store, stats, local_err, max_bytes=0_int64)
        call action_result_store_policy(max_age_seconds=0_int64)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, &
            'age-limited run succeeds')
        call test_assert(suite, stats%actions_retired == 1, &
            'only the record older than the age limit is retired')
        inquire (file=immutable_store_blob_path(store%objects, stale_blob), &
            exist=exists)
        call test_assert(suite, .not. exists, &
            'an expired record loses its objects below the cap')
        call expect_hit(21, .false., 'record unused beyond the age limit goes')
        call expect_hit(22, .true., 'record used within the age limit stays')
    end subroutine test_max_age

    subroutine test_reused_records()
        !! A record that was used again goes after those that never were, but
        !! neither the age limit nor the cap spares it because of them.
        type(action_result_store_t) :: fresh
        character(len=64) :: b, t
        integer(c_long_long), parameter :: DAY = 86400
        type(status_t) :: removed
        integer :: local_err, i

        call action_result_store_init(fresh, trim(root)//'/reused/v2', local_err)
        store = fresh
        do i = 51, 54
            call publish(i, 'reused-'//achar(48 + i - 50), b, t)
        end do
        call mark_reused(51)
        call mark_reused(52)
        call age_action(51, now - 40 * DAY)
        call age_action(52, now - 3 * DAY)
        call age_action(53, now - 2 * DAY)
        ! 54 stays within the grace period
        call action_result_store_policy(max_age_seconds=30_int64 * 86400_int64)
        call action_result_evict(store, stats, local_err, max_bytes=215000_int64)
        call action_result_store_policy(max_age_seconds=0_int64)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, 'run succeeds')
        call test_assert(suite, stats%actions == 4 .and. stats%actions_retired == 2, &
            'the overdue and the unused record go')
        call test_assert(suite, stats%bytes_after == kept_bytes(), &
            'the reported bytes are on the disk')
        call expect_hit(53, .false., 'an older reused record outlasts an unused one')
        call expect_hit(52, .true., 'a reused record stays while the rest fits')
        call expect_hit(51, .false., 'the age limit holds for reused records')
        inquire (file=record_path(51)//'.hot', exist=exists)
        call test_assert(suite, .not. exists, 'the mark goes with the record')
        call age_action(52, now - 3 * DAY)
        call action_result_evict(store, stats, local_err, max_bytes=80000_int64)
        call expect_hit(52, .false., 'the cap also holds for reused records')
        call expect_hit(54, .true., 'a recent record stays')
        ! as if its publication were not finished
        call file_remove(record_path(54), removed)
        call action_result_evict(store, stats, local_err, max_bytes=1_int64)
        inquire (file=immutable_store_blob_path(store%objects, b), exist=exists)
        call test_assert(suite, exists .and. stats%actions == 0, &
            'a recent object stays without a record')
    end subroutine test_reused_records

    integer(int64) function kept_bytes()
        !! What `du` counts for the objects.
        integer :: unit, ios, blocks
        character(len=512) :: name
        name = trim(root)//'/du.txt'
        call execute_command_line('cd '''//trim(store%root_dir)// &
            ''' && find blobs trees -type f -exec du -k {} + | awk ''{s+=$1} END {print s}'' > '''// &
            trim(name)//'''')
        blocks = -1
        open (newunit=unit, file=trim(name), status='old')
        read (unit, *, iostat=ios) blocks
        close (unit)
        kept_bytes = 1024_int64 * blocks
    end function kept_bytes

    subroutine test_nested_and_leased()
        !! Objects below a tree in a tree are needed too, also by a lease in the
        !! compact form, and an unreadable list of leases stops everything.
        type(action_result_store_t) :: fresh
        type(immutable_tree_entry_t) :: entry(1)
        character(len=64) :: b, t, outer, free_blob, free_tree
        integer :: local_err, unit, attempt

        call action_result_store_init(fresh, trim(root)//'/nested/v2', local_err)
        store = fresh
        call publish(61, 'nested', b, t)
        call publish(62, 'free', free_blob, free_tree)
        entry(1)%path = 'folder'
        entry(1)%role = 'subtree'
        entry(1)%mode = 493
        entry(1)%kind = IMMUTABLE_TREE
        entry(1)%object_id = t
        call immutable_store_put_tree(store%objects, entry, outer, local_err)
        call test_assert_equal_int(suite, 0, local_err, 'a tree with a tree')
        call age_action(61, now - 172800_c_long_long)
        call age_action(62, now - 172800_c_long_long)
        local_err = set_mtime(immutable_store_tree_path(store%objects, outer), &
            now - 172800_c_long_long)
        do attempt = 1, 2
            local_err = fortsched_test_remove_tree(trim(store%root_dir)//'/.fx-metadata/leases')
            if (attempt == 1) then
                local_err = fortsched_test_mkdir_p(trim(store%root_dir)//'/.fx-metadata/leases')
            else
                open (newunit=unit, file=trim(store%root_dir)//'/.fx-metadata/leases', &
                    status='replace', action='write')
                write (unit, '(a)') 'fxleases2|7'
                write (unit, '(a)') 'G|R||generation-owner|start-1|generation|tree'
                write (unit, '(a)') 'O|'//outer
                write (unit, '(a)') 'G|R||fx-publisher|start-1|publication|tree'
                write (unit, '(a)') 'O|'//free_tree
                close (unit)
            end if
            call action_result_evict(store, stats, local_err, max_bytes=1_int64)
            inquire (file=immutable_store_blob_path(store%objects, free_blob), exist=exists)
            if (attempt == 1) then
                call test_assert(suite, local_err /= ACTION_RESULT_OK .and. exists .and. &
                    stats%actions_retired == 0, 'unreadable leases stop the run')
            else
                call test_assert(suite, local_err == ACTION_RESULT_OK .and. .not. exists, &
                    'an object without a lease goes')
            end if
        end do
        inquire (file=immutable_store_blob_path(store%objects, b), exist=exists)
        call test_assert(suite, exists, 'a lease keeps what is below a nested tree')
    end subroutine test_nested_and_leased

    subroutine mark_reused(i)
        integer, intent(in) :: i
        integer :: unit
        open (newunit=unit, file=record_path(i)//'.hot', status='new')
        close (unit)
    end subroutine mark_reused

    function record_path(i) result(path)
        integer, intent(in) :: i
        character(len=:), allocatable :: path
        character(len=64) :: key
        key = action_result_action_key(key_name(i))
        path = trim(store%root_dir)//'/actions/sha256/'//key(1:2)//'/'//key
    end function record_path

    subroutine test_non_durable()
        !! Without fsync barriers a publication is still read back whole.
        type(action_result_store_t) :: fresh
        character(len=64) :: quick_blob, quick_tree
        integer :: local_err, unit, blob_size
        type(status_t) :: removed

        call action_result_store_init(fresh, trim(root)//'/quick/v2', local_err)
        store = fresh
        call action_result_store_policy(durable=.false.)
        call publish(31, 'quick', quick_blob, quick_tree)
        ! A crash without fsync may leave the blob short; republishing the
        ! same content replaces it.
        call file_remove(immutable_store_blob_path(store%objects, quick_blob), removed)
        open (newunit=unit, file=immutable_store_blob_path(store%objects, &
            quick_blob), status='new', action='write')
        write (unit, '(a)') 'short'
        close (unit)
        call publish(32, 'quick', quick_blob, quick_tree)
        inquire (file=immutable_store_blob_path(store%objects, quick_blob), &
            size=blob_size)
        call test_assert(suite, blob_size == PAYLOAD, &
            'a non-durable store replaces a damaged blob')
        call action_result_store_policy(durable=.true.)
        call expect_hit(31, .true., 'a non-durable publication is found')
        inquire (file=immutable_store_blob_path(store%objects, quick_blob), &
            exist=exists)
        call test_assert(suite, exists, 'a non-durable publication keeps its blob')
    end subroutine test_non_durable

    subroutine test_deferred_maintenance()
        !! A publication that finds maintenance due only records it; the
        !! eviction runs in action_result_run_maintenance, once.
        type(action_result_store_t) :: fresh
        character(len=64) :: old_blob, old_tree, new_blob, new_tree
        integer :: local_err

        call action_result_store_init(fresh, trim(root)//'/deferred/v2', local_err, &
            max_bytes=1_int64)
        store = fresh
        call publish(41, 'old', old_blob, old_tree)
        call age_action(41, now - 172800_c_long_long)
        call action_result_store_policy(interval_seconds=0_int64)
        call publish(42, 'new', new_blob, new_tree)
        call expect_hit(41, .true., 'a publication does not evict in place')
        call age_action(41, now - 172800_c_long_long)
        call action_result_run_maintenance()
        call action_result_store_policy(interval_seconds=huge(0_int64))
        call expect_hit(41, .false., 'deferred maintenance evicts the old record')
    end subroutine test_deferred_maintenance

    subroutine test_stale_and_dangling()
        type(action_result_store_t) :: fresh
        character(len=64) :: b, t
        character(len=:), allocatable :: shard, old_temp, young_temp, action_tmp
        character(len=64) :: key
        integer :: unit, local_err

        call action_result_store_init(fresh, trim(root)//'/stale/v2', local_err)
        store = fresh
        call publish(21, 'dangling', b, t)
        call publish(22, 'kept', b, t)
        ! Remove action 21's tree: its record now dangles.
        call publish(23, 'other', b, t)
        local_err = fortsched_test_remove_tree(immutable_store_tree_path(store%objects, t))
        shard = trim(root)//'/stale/v2/blobs/sha256/'//b(1:2)
        old_temp = shard//'/.fx-owned-999999-1'
        young_temp = shard//'/.fx-owned-999999-2'
        local_err = fortsched_test_mkdir_p(old_temp)
        local_err = fortsched_test_mkdir_p(young_temp)
        local_err = set_mtime(old_temp, now - 172800_c_long_long)
        key = action_result_action_key(key_name(22))
        action_tmp = trim(root)//'/stale/v2/actions/sha256/'//key(1:2)// &
            '/.tmp.h.1.1'
        open (newunit=unit, file=action_tmp, status='replace', action='write')
        write (unit, '(a)') 'partial'
        close (unit)
        local_err = set_mtime(action_tmp, now - 172800_c_long_long)
        action_tmp = trim(root)//'/stale/v2/actions/sha256/'//key(1:2)//'/'//key// &
            '.tmp-0123456789abcdef'
        open (newunit=unit, file=action_tmp, status='replace', action='write')
        write (unit, '(a)') 'partial'
        close (unit)
        local_err = set_mtime(action_tmp, now - 172800_c_long_long)
        call action_result_evict(store, stats, local_err, max_bytes=0_int64)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, &
            'run with a dangling record succeeds')
        call test_assert(suite, stats%temps_removed == 3, &
            'stale staging directory and both record temps are reaped')
        inquire (file=old_temp//'/.', exist=exists)
        call test_assert(suite, .not. exists, 'stale staging directory is removed')
        inquire (file=young_temp//'/.', exist=exists)
        call test_assert(suite, exists, 'young staging directory is kept')
        call expect_hit(23, .false., 'dangling record is a miss, not a hit')
        call expect_hit(22, .true., 'intact action still hits')
    end subroutine test_stale_and_dangling

    subroutine publish(i, text, blob_id, tree_id)
        integer, intent(in) :: i
        character(len=*), intent(in) :: text
        character(len=64), intent(out) :: blob_id, tree_id
        character(len=512) :: source(1)
        character(len=PAYLOAD) :: bytes
        type(immutable_tree_entry_t) :: entry(1)
        integer :: unit, local_err, j
        integer(int64) :: state

        ! Incompressible bytes, so allocated sizes match on compressing
        ! filesystems; the text prefix distinguishes payloads.
        state = 12345_int64
        do j = 1, PAYLOAD
            state = ieor(state, ishft(state, 13))
            state = ieor(state, ishft(state, -7))
            state = ieor(state, ishft(state, 17))
            bytes(j:j) = achar(int(modulo(ishft(state, -24), 256_int64)))
        end do
        bytes(1:len(text)) = text
        source(1) = trim(root)//'/source-'//key_name(i)
        open (newunit=unit, file=trim(source(1)), status='replace', &
            access='stream', form='unformatted')
        write (unit) bytes
        close (unit)
        entry(1)%path = 'object'
        entry(1)%role = 'object'
        entry(1)%mode = 420
        call action_result_publish_files(store, key_name(i), source, entry, &
            tree_id, local_err)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, &
            'fixture action publishes')
        blob_id = entry(1)%object_id
    end subroutine publish

    subroutine age_action(i, mtime)
        !! Age the record and its objects as if last used at mtime.
        integer, intent(in) :: i
        integer(c_long_long), intent(in) :: mtime
        character(len=64) :: key, id
        type(immutable_tree_entry_t), allocatable :: entries(:)
        integer :: local_err, j

        key = action_result_action_key(key_name(i))
        call action_result_lookup(store, key_name(i), entries, id, local_err)
        local_err = set_mtime(trim(store%root_dir)//'/actions/sha256/'// &
            key(1:2)//'/'//key, mtime)
        if (.not. allocated(entries)) return
        local_err = set_mtime(immutable_store_tree_path(store%objects, id), mtime)
        do j = 1, size(entries)
            local_err = set_mtime(immutable_store_blob_path(store%objects, &
                entries(j)%object_id), mtime)
        end do
    end subroutine age_action

    subroutine expect_hit(i, hit, label)
        integer, intent(in) :: i
        logical, intent(in) :: hit
        character(len=*), intent(in) :: label
        type(immutable_tree_entry_t), allocatable :: entries(:)
        character(len=64) :: id
        integer :: local_err

        call action_result_lookup(store, key_name(i), entries, id, local_err)
        if (hit) then
            call test_assert_equal_int(suite, ACTION_RESULT_OK, local_err, label)
        else
            call test_assert(suite, local_err /= ACTION_RESULT_OK, label)
        end if
    end subroutine expect_hit

    function key_name(i) result(name)
        integer, intent(in) :: i
        character(len=:), allocatable :: name
        character(len=16) :: text

        write (text, '(a,i0)') 'evict-action-', i
        name = trim(text)
    end function key_name
end program test_action_result_evict
