module fx_action_result_store
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, &
        c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_info, file_remove, &
        name_rename, random_name, time_now, KIND_FILE
    use fx_action_files
    use fx_store_files, only: store_set_durable
    use fx_cache_key, only: cache_digest
    use fx_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_CORRUPT, &
        IMMUTABLE_MISSING
    use fx_immutable_manifest, only: immutable_tree_entry_t, &
        immutable_id_valid, immutable_manifest_parse, &
        immutable_entries_canonical, immutable_manifest_encode
    use fx_immutable_store, only: immutable_store_t, immutable_store_init, &
        immutable_store_put_blob, immutable_store_hash_file, &
        immutable_store_materialize_blob_ephemeral, IMMUTABLE_MATERIALIZE_AUTO
    use fx_immutable_tree, only: immutable_store_put_tree, &
        immutable_store_verify_entries
    use fx_immutable_owned, only: owned_open_store, owned_read_manifest, &
        owned_close
    use fx_immutable_gc, only: immutable_store_collect, IMMUTABLE_GC_CHANGED
    use fx_action_result_record, only: ACTION_RECORD_BOUND, &
        ACTION_RECORD_CONFLICT, action_result_bound_record, &
        action_result_conflict_encode, action_result_record_parse
    implicit none
    private

    integer, parameter, public :: ACTION_RESULT_OK = 0
    integer, parameter, public :: ACTION_RESULT_CONFLICT = 1
    integer, parameter, public :: ACTION_RESULT_QUARANTINED = 2
    integer, parameter, public :: ACTION_RESULT_MISSING = 3
    integer, parameter, public :: ACTION_RESULT_INVALID = 4
    integer, parameter, public :: ACTION_RESULT_IO_ERROR = 5
    integer, parameter, public :: ACTION_RESULT_CORRUPT = 6
    integer, parameter, public :: ACTION_RESULT_UNSUPPORTED = 7

    integer, parameter :: HASH_LEN = 64

    type, public :: action_result_store_t
        type(immutable_store_t) :: objects
        character(len=:), allocatable :: root_dir
        logical :: initialized = .false.
        !! Size cap of this store; 0 uses the process policy.
        integer(int64) :: max_bytes = 0_int64
        !! Set by fx_tiered_store for its RAM tier, whose keys are namespaced.
        logical :: ram_tier = .false.
    end type action_result_store_t

    !! A read handle names one action; it holds no lease or lock.
    type, public :: action_result_read_t
        private
        character(len=:), allocatable :: action_key
        character(len=:), allocatable :: store_root
        logical :: active = .false.
    end type action_result_read_t

    !! A sample exists only when this tick actually attempts CAS collection.
    !! Allocated bytes precede deletion; reclaimed bytes belong to that pass.
    !! CAS block counts exclude materializations and can include shared extents.
    type, public :: action_result_pressure_t
        logical :: sampled = .false.
        logical :: complete = .false.
        integer(int64) :: sampled_at = 0_int64
        integer :: status = IMMUTABLE_OK
        integer :: objects = 0
        integer(int64) :: allocated_bytes = 0_int64
        integer(int64) :: reclaimed_bytes = 0_int64
        integer(int64) :: pressure_bytes = 8589934592_int64
        integer :: pressure_objects = 100000
    end type action_result_pressure_t

    public :: action_result_store_init, action_result_put_blob
    public :: action_result_publish, action_result_publish_files
    public :: action_result_lookup, action_result_conflicts
    public :: action_result_read_acquire, action_result_read_lookup, &
        action_result_read_release
    public :: action_result_preview, action_result_manifest_preview, &
        action_result_preview_confirm
    public :: action_result_materialize_blob, action_result_action_key, &
        action_result_action_key_parts, action_result_compile_action_key
    public :: action_result_file_mode
    public :: action_result_retire, action_result_retire_key
    public :: action_result_maintenance_tick
    public :: action_result_store_policy, action_result_evict, &
        action_result_run_maintenance
    public :: action_result_evict_stats_t

    !! Eviction outcome; bytes are allocated object bytes (blobs and trees).
    type :: action_result_evict_stats_t
        integer(int64) :: bytes_before = 0_int64
        integer(int64) :: bytes_after = 0_int64
        integer(int64) :: actions = 0_int64
        integer(int64) :: actions_retired = 0_int64
        integer(int64) :: objects_deleted = 0_int64
        integer(int64) :: temps_removed = 0_int64
        logical :: over_cap = .false.
    end type action_result_evict_stats_t

    ! Size policy applied after publications (see action_result_store_policy).
    integer(int64), save :: policy_max_bytes = 10_int64 * 1024_int64**3
    integer(int64), save :: policy_grace = 3600_int64
    integer(int64), save :: policy_max_age = 0_int64
    type(action_result_store_t), save :: pending(8)
    integer, save :: n_pending = 0
    integer(int64), save :: policy_interval = 300_int64
    integer(int64), save :: policy_temp_age = 86400_int64

    interface
        integer(c_int) function c_store_evict(root, max_bytes, low_bytes, grace, &
                temp_age, max_age, stats) bind(C, name='fx_store_evict')
            import :: c_int, c_char, c_long_long
            character(kind=c_char), intent(in) :: root(*)
            integer(c_long_long), value :: max_bytes, low_bytes, grace, temp_age, &
                max_age
            integer(c_long_long), intent(out) :: stats(7)
        end function c_store_evict
        integer(c_int) function c_store_evict_due(root, interval) &
                bind(C, name='fx_store_evict_due')
            import :: c_int, c_char, c_long_long
            character(kind=c_char), intent(in) :: root(*)
            integer(c_long_long), value :: interval
        end function c_store_evict_due
    end interface

contains

    subroutine action_result_store_init(store, root_dir, ierr, max_bytes)
        type(action_result_store_t), intent(out) :: store
        character(len=*), intent(in) :: root_dir
        integer, intent(out) :: ierr
        integer(int64), intent(in), optional :: max_bytes

        call immutable_store_init(store%objects, trim(root_dir), ierr)
        if (ierr /= IMMUTABLE_OK) return
        store%root_dir = store%objects%root_dir
        store%initialized = .true.
        if (present(max_bytes)) store%max_bytes = max(0_int64, max_bytes)
    end subroutine action_result_store_init

    subroutine action_result_put_blob(store, source_path, blob_id, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: source_path
        character(len=HASH_LEN), intent(out) :: blob_id
        integer, intent(out) :: ierr

        blob_id = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        call immutable_store_put_blob(store%objects, trim(source_path), blob_id, &
            ierr)
        if (ierr /= IMMUTABLE_OK) then
            if (ierr == IMMUTABLE_CORRUPT) then
                ierr = ACTION_RESULT_CORRUPT
            else
                ierr = ACTION_RESULT_IO_ERROR
            end if
        end if
    end subroutine action_result_put_blob

    subroutine action_result_file_mode(source_path, mode, ierr)
        character(len=*), intent(in) :: source_path
        integer, intent(out) :: mode, ierr
        type(file_info_t) :: info
        type(status_t) :: status

        mode = 0
        ierr = ACTION_RESULT_INVALID
        call file_info(trim(source_path), info, status, follow=.false.)
        if (.not. status%ok() .or. info%kind /= KIND_FILE) return
        mode = iand(info%permissions, int(o'777'))
        ierr = ACTION_RESULT_OK
    end subroutine action_result_file_mode

    subroutine action_result_publish(store, action_id, entries, result_id, ierr)
        !! Bind the action to its result tree. Objects are freshened by
        !! put_tree/put_blob, so a collector honouring its grace period keeps
        !! them until this binding is visible. The record is replaced by
        !! rename; the per-action lock only narrows same-host conflict races
        !! (flock is host-local on BeeGFS), and correctness never depends on it.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr

        character(len=HASH_LEN) :: key, current, ids(2), temporary_id
        character(len=:), allocatable :: record, manifest, existing
        type(immutable_tree_entry_t), allocatable :: sorted_entries(:)
        type(file_t) :: lock
        integer :: code, verify_status, parse_status

        result_id = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        key = action_result_action_key(action_id)
        if (.not. immutable_id_valid(key)) return

        call immutable_entries_canonical(entries, sorted_entries, verify_status)
        if (verify_status /= IMMUTABLE_OK) then
            ierr = ACTION_RESULT_CORRUPT
            return
        end if
        call immutable_manifest_encode(sorted_entries, manifest)
        result_id = sha256_string(manifest)
        call immutable_store_put_tree(store%objects, sorted_entries, result_id, &
            verify_status)
        if (verify_status /= IMMUTABLE_OK) then
            ierr = ACTION_RESULT_CORRUPT
            return
        end if

        call record_lock(store%root_dir, key, lock, code, wait=.true.)
        if (code /= RECORD_OK) then
            ierr = ACTION_RESULT_IO_ERROR
            return
        end if
        call record_read(store%root_dir, key, existing, code, used=.false.)
        if (code == RECORD_OK) then
            if (existing == retired_record(key)) code = RECORD_MISSING
        end if
        if (code == RECORD_MISSING) then
            record = action_result_bound_record(key, result_id)
            call write_record(store, key, record, ierr)
        else if (code /= RECORD_OK) then
            ierr = ACTION_RESULT_CORRUPT
        else
            call action_result_record_parse(existing, key, current, ids, &
                parse_status)
            if (parse_status == ACTION_RECORD_CONFLICT) then
                ierr = ACTION_RESULT_QUARANTINED
            else if (parse_status /= ACTION_RECORD_BOUND) then
                ierr = ACTION_RESULT_CORRUPT
            else if (current == result_id) then
                ierr = ACTION_RESULT_OK
            else
                ids(1) = current
                ids(2) = result_id
                if (ids(1) > ids(2)) then
                    temporary_id = ids(1)
                    ids(1) = ids(2)
                    ids(2) = temporary_id
                end if
                call action_result_conflict_encode(key, ids, record)
                call write_record(store, key, record, ierr)
                if (ierr == ACTION_RESULT_OK) ierr = ACTION_RESULT_CONFLICT
            end if
        end if
        call record_unlock(lock, code)
        if (code /= RECORD_OK) ierr = ACTION_RESULT_IO_ERROR
        if (ierr == ACTION_RESULT_OK) call maybe_maintain_after_publish(store)
    end subroutine action_result_publish

    subroutine action_result_store_policy(max_bytes, grace_seconds, &
            interval_seconds, temp_age_seconds, max_age_seconds, durable)
        !! Set the size policy for this process. max_bytes 0 disables the cap.
        !! Records unused for max_age_seconds are evicted even under the cap
        !! (0, the default, disables the age limit; it is at least the grace).
        !! durable=.false. skips fsync barriers for a cache whose entries can
        !! be recomputed; a crash may then leave unreadable entries.
        !! Entries used or published within grace_seconds are never evicted,
        !! so the cap is soft while that much data is in active use. Reads
        !! refresh a record's last-use stamp at a quarter of the grace period
        !! (at most every 300 s), which keeps used entries out of eviction.
        integer(int64), intent(in), optional :: max_bytes, grace_seconds, &
            interval_seconds, temp_age_seconds, max_age_seconds
        logical, intent(in), optional :: durable
        if (present(max_bytes)) policy_max_bytes = max(0_int64, max_bytes)
        if (present(grace_seconds)) policy_grace = max(4_int64, grace_seconds)
        if (present(interval_seconds)) &
            policy_interval = max(0_int64, interval_seconds)
        if (present(temp_age_seconds)) &
            policy_temp_age = max(policy_grace, temp_age_seconds)
        if (present(max_age_seconds)) policy_max_age = max(0_int64, max_age_seconds)
        if (present(durable)) call store_set_durable(durable)
        call record_set_touch_interval(min(300_int64, policy_grace / 4_int64))
    end subroutine action_result_store_policy

    subroutine action_result_evict(store, stats, ierr, max_bytes)
        !! Enforce the size cap now: retire least recently used records and
        !! delete unreachable objects down to 80 % of the cap, and retire
        !! records older than the age limit, sparing everything used within
        !! the grace period; remove stale staging files.
        type(action_result_store_t), intent(in) :: store
        type(action_result_evict_stats_t), intent(out) :: stats
        integer, intent(out) :: ierr
        integer(int64), intent(in), optional :: max_bytes
        integer(c_long_long) :: raw(7), cap
        integer(c_int) :: rc

        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        cap = int(policy_max_bytes, c_long_long)
        if (store%max_bytes > 0_int64) cap = int(store%max_bytes, c_long_long)
        if (present(max_bytes)) cap = int(max(0_int64, max_bytes), c_long_long)
        if (cap == 0_c_long_long) cap = huge(cap)
        rc = c_store_evict(store%root_dir//c_null_char, cap, &
            cap - cap / 5_c_long_long, int(policy_grace, c_long_long), &
            int(policy_temp_age, c_long_long), int(policy_max_age, c_long_long), &
            raw)
        stats%bytes_before = raw(1)
        stats%bytes_after = raw(2)
        stats%actions = raw(3)
        stats%actions_retired = raw(4)
        stats%objects_deleted = raw(5)
        stats%temps_removed = raw(6)
        stats%over_cap = raw(7) /= 0_c_long_long
        ierr = ACTION_RESULT_IO_ERROR
        if (rc == 0_c_int) ierr = ACTION_RESULT_OK
        if (rc == -3_c_int) ierr = ACTION_RESULT_UNSUPPORTED
    end subroutine action_result_evict

    subroutine maybe_maintain_after_publish(store)
        !! Size housekeeping at most once per policy interval per store; its
        !! status never affects the durable publish result. A publication only
        !! records that a store is due: the eviction scans the whole store, so
        !! it runs once, after the work (action_result_run_maintenance), not
        !! in every thread of a parallel build.
        type(action_result_store_t), intent(in) :: store
        integer :: i
        logical :: known

        known = .false.
        !$omp critical (fx_maintenance_pending)
        do i = 1, n_pending
            if (pending(i)%root_dir == store%root_dir) known = .true.
        end do
        if (.not. known .and. n_pending < size(pending)) then
            if (c_store_evict_due(store%root_dir//c_null_char, &
                int(policy_interval, c_long_long)) == 1_c_int) then
                n_pending = n_pending + 1
                pending(n_pending) = store
            end if
        end if
        !$omp end critical (fx_maintenance_pending)
    end subroutine maybe_maintain_after_publish

    subroutine action_result_run_maintenance()
        !! Run the evictions publications found due. Call once the work is
        !! done (at process exit); without the call they run in the next
        !! process that publishes into the store after its interval.
        type(action_result_evict_stats_t) :: stats
        integer :: i, status

        !$omp critical (fx_maintenance_pending)
        do i = 1, n_pending
            call action_result_evict(pending(i), stats, status)
        end do
        n_pending = 0
        !$omp end critical (fx_maintenance_pending)
    end subroutine action_result_run_maintenance

    subroutine action_result_retire(store, action_id, min_age_seconds, retired, ierr)
        !! Retire one action identified by its external action ID.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        integer, intent(in) :: min_age_seconds
        logical, intent(out) :: retired
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: key

        key = action_result_action_key(action_id)
        call action_result_retire_key(store, key, min_age_seconds, &
            retired, ierr)
    end subroutine action_result_retire

    subroutine action_result_retire_key(store, key, min_age_seconds, retired, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key
        integer, intent(in) :: min_age_seconds
        logical, intent(out) :: retired
        integer, intent(out) :: ierr

        call retire_key_impl(store, key, min_age_seconds, retired, ierr, .false.)
    end subroutine action_result_retire_key

    subroutine retire_key_impl(store, key, min_age_seconds, retired, &
            ierr, nonblocking)
        !! Retire one record unused for at least min_age_seconds (its mtime is
        !! the last-use stamp). Conflict records age out the same way; legacy
        !! RETIRED markers are removed regardless of age. The key is the exact
        !! 64-hex action filename for bounded scanners.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key
        integer, intent(in) :: min_age_seconds
        logical, intent(out) :: retired
        integer, intent(out) :: ierr
        logical, intent(in) :: nonblocking
        character(len=HASH_LEN) :: bound, ids(2)
        character(len=:), allocatable :: text
        type(file_t) :: lock
        integer :: code, parse_status

        retired = .false.
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized .or. min_age_seconds < 0) return
        if (.not. immutable_id_valid(key)) return
        call record_lock(store%root_dir, key, lock, code, wait=.not. nonblocking)
        if (code == RECORD_BUSY) then
            ierr = ACTION_RESULT_OK
            return
        end if
        ierr = ACTION_RESULT_IO_ERROR
        if (code /= RECORD_OK) return
        call record_read(store%root_dir, key, text, code, used=.false.)
        if (code == RECORD_OK .and. text /= retired_record(key)) then
            call action_result_record_parse(text, key, bound, ids, parse_status)
            code = RECORD_ERROR
            if (parse_status == ACTION_RECORD_CONFLICT .or. &
                parse_status == ACTION_RECORD_BOUND) call record_age( &
                store%root_dir, key, int(min_age_seconds, int64), code)
        end if
        select case (code)
        case (RECORD_OK)
            call record_remove(store%root_dir, key, code)
            retired = code == RECORD_OK
            if (retired) ierr = ACTION_RESULT_OK
        case (RECORD_YOUNG)
            ierr = ACTION_RESULT_OK
        case (RECORD_MISSING)
            ierr = ACTION_RESULT_MISSING
        case default
            ierr = ACTION_RESULT_CORRUPT
        end select
        call record_unlock(lock, code)
        if (code /= RECORD_OK) ierr = ACTION_RESULT_IO_ERROR
    end subroutine retire_key_impl

    subroutine action_result_maintenance_tick(store, scanned, retired, deleted, &
            ierr, max_scan, min_age_seconds, pressure_bytes, pressure_objects, &
            max_delete, gc_interval_seconds, pressure)
        !! Run a persistent sweep. max_scan caps action directory entries and
        !! shard steps; GC separately inventories up to one million CAS objects.
        !! A busy owner skips without waiting. Fo calls this at owner start/stop.
        !! Any attempted collection advances the GC throttle, so an incomplete
        !! one is retried after gc_interval_seconds and not on the next tick.
        type(action_result_store_t), intent(in) :: store
        integer, intent(out) :: scanned, retired, deleted, ierr
        integer, intent(in), optional :: max_scan, pressure_objects, max_delete
        integer(int64), intent(in), optional :: min_age_seconds, &
            pressure_bytes, gc_interval_seconds
        type(action_result_pressure_t), intent(out), optional :: pressure
        type(file_t) :: owner
        type(sweep_t) :: sweep
        character(len=HASH_LEN) :: key
        integer(int64) :: now
        integer :: budget, code
        integer :: scan_cap, delete_cap, object_cap, retire_status
        integer :: objects_scanned, collected_status
        integer(int64) :: age_floor, byte_cap, gc_interval
        integer(int64) :: allocated_bytes, reclaimed_bytes
        logical :: did_retire

        scanned = 0
        retired = 0
        deleted = 0
        ierr = ACTION_RESULT_INVALID
        if (present(pressure)) pressure = action_result_pressure_t()
        if (.not. store%initialized) return
        scan_cap = 64
        if (present(max_scan)) scan_cap = max_scan
        delete_cap = 32
        if (present(max_delete)) delete_cap = max_delete
        object_cap = 100000
        if (present(pressure_objects)) object_cap = pressure_objects
        age_floor = 30_int64 * 24_int64 * 3600_int64
        if (present(min_age_seconds)) age_floor = min_age_seconds
        byte_cap = 8_int64 * 1024_int64 * 1024_int64 * 1024_int64
        if (present(pressure_bytes)) byte_cap = pressure_bytes
        gc_interval = 3600_int64
        if (present(gc_interval_seconds)) gc_interval = gc_interval_seconds
        if (present(pressure)) then
            pressure%pressure_bytes = byte_cap
            pressure%pressure_objects = object_cap
        end if
        if (scan_cap < 1 .or. scan_cap > 4096 .or. delete_cap < 0 .or. &
            delete_cap > 4096 .or. object_cap < 0 .or. age_floor < 0 .or. &
            byte_cap < 0 .or. gc_interval < 0 .or. &
            age_floor > int(huge(0), int64)) return
        call sweep_begin(store%root_dir, owner, code)
        if (code == RECORD_BUSY) then
            ierr = ACTION_RESULT_OK
            return
        end if
        ierr = ACTION_RESULT_IO_ERROR
        if (code /= RECORD_OK) return
        call sweep_load(store%root_dir, sweep, code)
        if (code /= RECORD_OK) goto 900
        now = time_now()/1000000000_int64
        budget = scan_cap
        do while (budget > 0)
            call sweep_next(store%root_dir, sweep, budget, key, code)
            if (code /= RECORD_OK) goto 900
            if (len_trim(key) == 0) exit
            scanned = scanned + 1
            call retire_key_impl(store, key, int(age_floor), &
                did_retire, retire_status, .true.)
            if (retire_status /= ACTION_RESULT_OK .and. &
                retire_status /= ACTION_RESULT_MISSING .and. &
                retire_status /= ACTION_RESULT_QUARANTINED) goto 900
            if (did_retire) retired = retired + 1
        end do
        sweep%last_scan = now
        call sweep_save(store%root_dir, sweep, code)
        if (code /= RECORD_OK) goto 900
        if (now - sweep%last_gc >= gc_interval) then
            call immutable_store_collect(store%objects, 1000000, delete_cap, &
                age_floor, byte_cap, object_cap, objects_scanned, &
                allocated_bytes, deleted, reclaimed_bytes, collected_status)
            ! The inventory above already walked the whole CAS. Record the
            ! attempt before the outcome branches: a store whose lease epoch
            ! keeps moving never completes a collection, and re-walking it on
            ! every tick is the cost this throttle exists to bound.
            sweep%last_gc = now
            call sweep_save(store%root_dir, sweep, code)
            if (code /= RECORD_OK) goto 900
            if (present(pressure)) then
                pressure%sampled = .true.
                pressure%complete = collected_status == IMMUTABLE_OK
                pressure%sampled_at = now
                pressure%status = collected_status
                pressure%objects = objects_scanned
                pressure%allocated_bytes = allocated_bytes
                pressure%reclaimed_bytes = reclaimed_bytes
            end if
            if (collected_status == IMMUTABLE_GC_CHANGED) then
                ierr = ACTION_RESULT_OK
                goto 900
            end if
            if (collected_status /= IMMUTABLE_OK) goto 900
        end if
        ierr = ACTION_RESULT_OK
900     call record_unlock(owner, code)
        if (code /= RECORD_OK) ierr = ACTION_RESULT_IO_ERROR
    end subroutine action_result_maintenance_tick

    function retired_record(key) result(record)
        character(len=*), intent(in) :: key
        character(len=19 + len_trim(key)) :: record

        record = 'FXACTION2'//achar(10)//trim(key)//achar(10)// &
            'RETIRED'//achar(10)
    end function retired_record

    subroutine action_result_publish_files(store, action_id, source_paths, &
            entries, result_id, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id, source_paths(:)
        type(immutable_tree_entry_t), intent(inout) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr
        integer :: i

        result_id = ''
        ierr = ACTION_RESULT_INVALID
        if (size(source_paths) /= size(entries)) return
        ierr = ACTION_RESULT_OK
        do i = 1, size(entries)
            call action_result_put_blob(store, trim(source_paths(i)), &
                entries(i)%object_id, ierr)
            if (ierr /= ACTION_RESULT_OK) return
        end do
        call action_result_publish(store, action_id, entries, result_id, ierr)
    end subroutine action_result_publish_files

    subroutine action_result_read_acquire(store, action_id, read, ierr)
        !! Open a read handle. Reads take no lease and no lock: the binding
        !! read refreshes the record's last-use stamp, collectors spare
        !! entries used within their grace period, and every object is
        !! hash-verified, so a concurrent eviction yields a miss, never bytes
        !! of another action.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        type(action_result_read_t), intent(out) :: read
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: key

        read%active = .false.
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        key = action_result_action_key(action_id)
        if (.not. immutable_id_valid(key)) return
        read%action_key = key
        read%store_root = store%root_dir
        read%active = .true.
        ierr = ACTION_RESULT_OK
    end subroutine action_result_read_acquire

    subroutine action_result_read_release(store, read, ierr)
        type(action_result_store_t), intent(in) :: store
        type(action_result_read_t), intent(inout) :: read
        integer, intent(out) :: ierr

        ierr = ACTION_RESULT_INVALID
        if (.not. read%active) return
        if (.not. store%initialized) return
        if (.not. allocated(read%store_root)) return
        if (read%store_root /= store%root_dir) return
        read%active = .false.
        ierr = ACTION_RESULT_OK
    end subroutine action_result_read_release

    subroutine action_result_lookup(store, action_id, entries, result_id, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr
        type(action_result_read_t) :: read
        integer :: release_status

        result_id = ''
        call action_result_read_acquire(store, action_id, read, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        call action_result_read_lookup(store, read, entries, result_id, ierr)
        call action_result_read_release(store, read, release_status)
        if (release_status /= ACTION_RESULT_OK .and. &
            ierr == ACTION_RESULT_OK) ierr = ACTION_RESULT_IO_ERROR
    end subroutine action_result_lookup

    subroutine action_result_preview(store, action_id, entries, result_id, ierr)
        !! Read a validated bound snapshot without acquiring a graph lease.
        !! Call action_result_preview_confirm after checking local outputs.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: snapshot
        integer :: verify_status

        result_id = ''
        call action_result_manifest_preview(store, action_id, entries, &
            snapshot, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        call immutable_store_verify_entries(store%objects, entries, verify_status)
        if (verify_status /= IMMUTABLE_OK) then
            if (allocated(entries)) deallocate(entries)
            ierr = ACTION_RESULT_CORRUPT
            return
        end if
        result_id = snapshot
        ierr = ACTION_RESULT_OK
    end subroutine action_result_preview

    subroutine action_result_manifest_preview(store, action_id, entries, &
            result_id, ierr)
        !! Read the bound, descriptor-verified root manifest without traversing
        !! its payload graph. Verify the graph before reporting a hit or restoring.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: key, snapshot

        result_id = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        key = action_result_action_key(action_id)
        if (.not. immutable_id_valid(key)) return
        call action_result_record_snapshot(store, key, snapshot, &
            ACTION_RESULT_MISSING, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        call read_result_tree(store, snapshot, entries, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        result_id = snapshot
    end subroutine action_result_manifest_preview

    subroutine action_result_preview_confirm(store, action_id, result_id, ierr)
        !! Confirm a preview still names the action's bound, non-conflicting result.
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id, result_id
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: key

        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        key = action_result_action_key(action_id)
        if (.not. immutable_id_valid(key)) return
        if (.not. immutable_id_valid(result_id)) return
        call action_result_record_confirm(store, key, result_id, &
            ACTION_RESULT_MISSING, ierr)
    end subroutine action_result_preview_confirm

    subroutine action_result_record_snapshot(store, key, result_id, &
            missing_status, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(in) :: missing_status
        integer, intent(out) :: ierr
        character(len=:), allocatable :: text
        character(len=HASH_LEN) :: current, ids(2)
        integer :: code, parse_status

        result_id = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        if (.not. immutable_id_valid(key)) return
        call record_read(store%root_dir, key, text, code, used=.true.)
        if (code /= RECORD_OK) then
            ierr = missing_status
            if (code /= RECORD_MISSING) ierr = ACTION_RESULT_CORRUPT
            return
        end if
        if (text == retired_record(key)) then
            ierr = ACTION_RESULT_MISSING
            return
        end if
        call action_result_record_parse(text, key, current, ids, parse_status)
        if (parse_status == ACTION_RECORD_CONFLICT) then
            ierr = ACTION_RESULT_QUARANTINED
            return
        end if
        if (parse_status /= ACTION_RECORD_BOUND) then
            ierr = ACTION_RESULT_CORRUPT
            return
        end if
        result_id = current
        ierr = ACTION_RESULT_OK
    end subroutine action_result_record_snapshot

    subroutine action_result_record_confirm(store, key, expected_id, &
            missing_status, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key, expected_id
        integer, intent(in) :: missing_status
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: current

        call action_result_record_snapshot(store, key, current, &
            missing_status, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        if (current /= expected_id) ierr = ACTION_RESULT_MISSING
    end subroutine action_result_record_confirm

    subroutine action_result_read_lookup(store, read, entries, result_id, ierr)
        !! Verify and load the manifest while the graph read handle remains active.
        type(action_result_store_t), intent(in) :: store
        type(action_result_read_t), intent(in) :: read
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        character(len=HASH_LEN), intent(out) :: result_id
        integer, intent(out) :: ierr

        character(len=HASH_LEN) :: key, snapshot
        integer :: verify_status

        result_id = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        if (.not. read%active) return
        if (.not. allocated(read%action_key)) return
        if (.not. allocated(read%store_root)) return
        if (read%store_root /= store%root_dir) return
        key = read%action_key
        if (.not. immutable_id_valid(key)) return
        call action_result_record_snapshot(store, key, snapshot, &
            ACTION_RESULT_MISSING, ierr)
        if (ierr /= ACTION_RESULT_OK) return

        ! Authenticate and parse the root once, then verify its complete graph
        ! outside the per-action publication lock.
        call read_result_tree(store, snapshot, entries, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        call immutable_store_verify_entries(store%objects, entries, verify_status)
        if (verify_status /= IMMUTABLE_OK) then
            if (allocated(entries)) deallocate(entries)
            ierr = ACTION_RESULT_CORRUPT
            return
        end if

        ! A second lock check provides the linearization point; conflicts win.
        call action_result_record_confirm(store, key, snapshot, &
            ACTION_RESULT_CORRUPT, ierr)
        if (ierr /= ACTION_RESULT_OK) return
        result_id = snapshot
        ierr = ACTION_RESULT_OK
    end subroutine action_result_read_lookup

    subroutine action_result_conflicts(store, action_id, ids, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: action_id
        character(len=HASH_LEN), intent(out) :: ids(2)
        integer, intent(out) :: ierr
        character(len=HASH_LEN) :: key, bound, parsed_ids(2)
        character(len=:), allocatable :: text
        integer :: code, status

        ids = ''
        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        key = action_result_action_key(action_id)
        call record_read(store%root_dir, key, text, code, used=.false.)
        ierr = ACTION_RESULT_MISSING
        if (code == RECORD_MISSING) return
        ierr = ACTION_RESULT_CORRUPT
        if (code /= RECORD_OK) return
        call action_result_record_parse(text, key, bound, parsed_ids, status)
        ierr = ACTION_RESULT_MISSING
        if (status /= ACTION_RECORD_CONFLICT) return
        ids = parsed_ids
        ierr = ACTION_RESULT_QUARANTINED
    end subroutine action_result_conflicts

    subroutine action_result_materialize_blob(store, blob_id, destination, &
            mode, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: blob_id, destination
        integer, intent(in) :: mode
        integer, intent(out) :: ierr
        logical :: cloned
        character(len=:), allocatable :: staging, unique
        type(status_t) :: status, ending

        ierr = ACTION_RESULT_INVALID
        if (.not. store%initialized) return
        call random_name(unique, status)
        if (.not. status%ok()) then
            ierr = ACTION_RESULT_IO_ERROR
            return
        end if
        staging = destination(:index(destination, '/', back=.true.))// &
            '.fx-result-'//unique
        ! Restored action outputs are rebuildable; their bytes and names need
        ! no fsync, which cost several directory syncs per restored object.
        call immutable_store_materialize_blob_ephemeral(store%objects, blob_id, &
            staging, mode, IMMUTABLE_MATERIALIZE_AUTO, cloned, ierr)
        if (ierr /= IMMUTABLE_OK) then
            call file_remove(staging, ending)
            if (ierr == IMMUTABLE_CORRUPT) then
                ierr = ACTION_RESULT_CORRUPT
            else if (ierr == IMMUTABLE_MISSING) then
                ierr = ACTION_RESULT_MISSING
            else
                ierr = ACTION_RESULT_IO_ERROR
            end if
            return
        end if
        call name_rename(staging, trim(destination), status)
        ierr = ACTION_RESULT_OK
        if (status%ok()) return
        call file_remove(staging, ending)
        ierr = ACTION_RESULT_IO_ERROR
    end subroutine action_result_materialize_blob

    function action_result_action_key(action_id) result(key)
        character(len=*), intent(in) :: action_id
        character(len=HASH_LEN) :: key

        if (immutable_id_valid(trim(action_id))) then
            key = trim(action_id)
        else
            key = sha256_string('FXACTIONKEY2'//achar(10)//trim(action_id))
        end if
    end function action_result_action_key

    function action_result_action_key_parts(parts, n_parts) result(key)
        !! Build an action key from length-prefixed compiler/action inputs.
        !! Callers include flags, toolchain, runtime and oracle identities as
        !! separate parts so delimiters or embedded whitespace cannot alias.
        character(len=*), intent(in) :: parts(:)
        integer, intent(in) :: n_parts
        character(len=HASH_LEN) :: key
        character(len=max(len(parts), 32)) :: framed(size(parts) + 1)

        key = ''
        if (n_parts < 1 .or. n_parts > size(parts)) return
        framed(1) = 'fx-action-key-v2'
        framed(2:n_parts + 1) = parts(1:n_parts)
        key = cache_digest(framed, n_parts + 1)
    end function action_result_action_key_parts

    function action_result_compile_action_key(source_key, flags, toolchain, &
            runtime, oracle) result(key)
        !! Compile-action identity requires every execution and oracle input.
        character(len=*), intent(in) :: source_key, flags, toolchain, runtime, oracle
        character(len=HASH_LEN) :: key
        character(len=max(len(source_key), len(flags), len(toolchain), &
            len(runtime), len(oracle))) :: parts(5)

        key = ''
        if (len_trim(source_key) == 0 .or. len_trim(toolchain) == 0 .or. &
            len_trim(runtime) == 0 .or. len_trim(oracle) == 0) return
        parts(1) = trim(source_key)
        parts(2) = trim(flags)
        parts(3) = trim(toolchain)
        parts(4) = trim(runtime)
        parts(5) = trim(oracle)
        key = action_result_action_key_parts(parts, size(parts))
    end function action_result_compile_action_key

    subroutine read_result_tree(store, result_id, entries, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: result_id
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        integer, intent(out) :: ierr
        character(len=:), allocatable :: text
        integer(c_int) :: root, cleanup
        integer :: verify_status

        ierr = ACTION_RESULT_CORRUPT
        root = owned_open_store(store%objects%root_dir//c_null_char)
        if (root < 0_c_int) return
        call owned_read_manifest(root, result_id, text, verify_status)
        cleanup = owned_close(root)
        if (verify_status /= IMMUTABLE_OK) return
        call immutable_manifest_parse(text, entries, verify_status)
        if (verify_status /= IMMUTABLE_OK) return
        ierr = ACTION_RESULT_OK
    end subroutine read_result_tree

    subroutine write_record(store, key, record, ierr)
        type(action_result_store_t), intent(in) :: store
        character(len=*), intent(in) :: key, record
        integer, intent(out) :: ierr
        integer :: code

        call record_write(store%root_dir, key, record, code)
        ierr = merge(ACTION_RESULT_OK, ACTION_RESULT_IO_ERROR, code == RECORD_OK)
    end subroutine write_record

end module fx_action_result_store
