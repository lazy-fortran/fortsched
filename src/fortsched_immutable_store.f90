module fortsched_immutable_store
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_open, &
        name_resolve, system_process_id, OPEN_READ
    use fortsched_store_files, only: store_durable, store_folder
    use fortsched_store_leases, only: lease_end, lease_roots, lease_roots_end, lease_take, &
        lease_take_graph
    use fortsched_store_objects, only: file_hash, object_check, object_folder, object_info, &
        object_path, object_put_file, object_renew, object_restore, restore_begin, restore_end
    use fortsched_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, &
        IMMUTABLE_INVALID, IMMUTABLE_MISSING, IMMUTABLE_CORRUPT, &
        IMMUTABLE_UNSUPPORTED
    use fortsched_immutable_manifest, only: immutable_id_valid, &
        immutable_tree_entry_t, IMMUTABLE_BLOB, IMMUTABLE_TREE
    implicit none
    private

    integer, parameter, public :: IMMUTABLE_MATERIALIZE_AUTO = 0
    integer, parameter, public :: IMMUTABLE_MATERIALIZE_COPY = 1
    integer, parameter, public :: IMMUTABLE_MATERIALIZE_CLONE = 2
    integer, parameter :: PATH_LIMIT = 4096
    integer, parameter :: HASH_LEN = 64

    type, public :: immutable_store_t
        character(len=:), allocatable :: root_dir
        character(len=:), allocatable :: writer_start
        logical :: initialized = .false.
    end type immutable_store_t

    type, public :: immutable_lease_t
        character(len=:), allocatable :: owner
        character(len=:), allocatable :: owner_start
        character(len=:), allocatable :: token
        character(len=:), allocatable :: store_root
        character(len=:), allocatable :: protected_kinds(:)
        character(len=:), allocatable :: protected_ids(:)
        logical :: active = .false.
        integer, allocatable :: blob_slots(:)
    end type immutable_lease_t


    public :: immutable_store_init, immutable_store_blob_path
    public :: immutable_store_tree_path, immutable_store_put_blob
    public :: immutable_store_verify_blob, immutable_store_freshen
    public :: immutable_store_materialize_blob
    public :: immutable_store_materialize_blob_ephemeral
    public :: immutable_store_root_set
    public :: immutable_store_reason_release
    public :: immutable_store_read_lease_acquire
    public :: immutable_store_graph_read_lease_acquire
    public :: immutable_store_publication_lease_acquire
    public :: immutable_store_publication_commit
    public :: immutable_store_lease_release
    public :: immutable_store_file_info
    public :: immutable_store_hash_file
    public :: immutable_lease_covers_blob
    public :: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID
    public :: IMMUTABLE_MISSING, IMMUTABLE_CORRUPT, IMMUTABLE_UNSUPPORTED
    public :: immutable_tree_entry_t, IMMUTABLE_BLOB, IMMUTABLE_TREE

contains

    pure integer function object_path_length(store, object_id) result(n)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id

        n = 0
        if (.not. store%initialized) return
        if (.not. immutable_id_valid(object_id)) return
        n = len(object_path(store%root_dir, IMMUTABLE_BLOB, object_id))
    end function object_path_length

    subroutine immutable_store_init(store, root_dir, ierr)
        type(immutable_store_t), intent(out) :: store
        character(len=*), intent(in) :: root_dir
        integer, intent(out) :: ierr
        character(len=:), allocatable :: whole
        type(status_t) :: status
        integer(int64) :: start_tick
        character(len=64) :: identity

        ierr = IMMUTABLE_INVALID
        if (len_trim(root_dir) == 0 .or. len_trim(root_dir) >= PATH_LIMIT) return
        ierr = IMMUTABLE_IO_ERROR
        call store_folder(object_folder(trim(root_dir), IMMUTABLE_BLOB), status)
        if (status%ok()) call store_folder(object_folder(trim(root_dir), IMMUTABLE_TREE), status)
        if (status%ok()) call name_resolve(trim(root_dir), whole, status)
        if (.not. status%ok()) return
        store%root_dir = whole
        call system_clock(start_tick)
        write(identity, '(A,I0,A,I0)') 'p', system_process_id(), 'c', start_tick
        store%writer_start = trim(identity)
        store%initialized = .true.
        ierr = IMMUTABLE_OK
    end subroutine immutable_store_init

    function immutable_store_blob_path(store, object_id) result(path)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id
        character(len=object_path_length(store, object_id)) :: path

        if (len(path) > 0) path = object_path(store%root_dir, IMMUTABLE_BLOB, object_id)
    end function immutable_store_blob_path

    function immutable_store_tree_path(store, object_id) result(path)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id
        character(len=object_path_length(store, object_id)) :: path

        if (len(path) > 0) path = object_path(store%root_dir, IMMUTABLE_TREE, object_id)
    end function immutable_store_tree_path

    !! The optional publication lease must cover this blob and remain active
    !! until the caller commits or releases that lease.
    subroutine immutable_store_put_blob(store, source_path, object_id, ierr, &
            protected_by)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: source_path
        character(len=HASH_LEN), intent(out) :: object_id
        integer, intent(out) :: ierr
        type(immutable_lease_t), intent(in), optional :: protected_by
        type(file_t) :: source
        type(status_t) :: status

        object_id = ''
        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        ierr = IMMUTABLE_IO_ERROR
        call file_open(source, trim(source_path), OPEN_READ, status)
        if (.not. status%ok()) return
        call file_hash(source, object_id, ierr)
        if (ierr == IMMUTABLE_OK) call put_open(store, source, object_id, ierr, protected_by)
        call file_close(source, status)
    end subroutine immutable_store_put_blob

    subroutine put_open(store, source, object_id, ierr, protected_by)
        type(immutable_store_t), intent(in) :: store
        type(file_t), intent(in) :: source
        character(len=*), intent(in) :: object_id
        integer, intent(out) :: ierr
        type(immutable_lease_t), intent(in), optional :: protected_by

        if (present(protected_by)) then
            ierr = IMMUTABLE_INVALID
            if (.not. lease_covers_blob(store, protected_by, object_id)) return
        end if
        ! No lease: an object that is there counts as used now instead, which
        ! keeps it from being collected on every computer.
        call object_check(store%root_dir, IMMUTABLE_BLOB, object_id, ierr)
        if (ierr == IMMUTABLE_OK) &
            call object_renew(store%root_dir, IMMUTABLE_BLOB, object_id, ierr)
        if (ierr /= IMMUTABLE_OK) &
            call object_put_file(store%root_dir, object_id, source, ierr)
    end subroutine put_open

    subroutine immutable_store_freshen(store, kind, object_id, ierr)
        !! Restart an object's collection grace period (kind 1 blob, 2 tree).
        !! A vanished object is reported missing so the caller republishes.
        type(immutable_store_t), intent(in) :: store
        integer, intent(in) :: kind
        character(len=*), intent(in) :: object_id
        integer, intent(out) :: ierr

        call object_renew(store%root_dir, kind, trim(object_id), ierr)
    end subroutine immutable_store_freshen

    subroutine immutable_store_verify_blob(store, object_id, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id
        integer, intent(out) :: ierr

        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        call object_check(store%root_dir, IMMUTABLE_BLOB, object_id, ierr)
    end subroutine immutable_store_verify_blob

    subroutine immutable_store_materialize_blob(store, object_id, dest_path, &
            mode, strategy, used_clone, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id, dest_path
        integer, intent(in) :: mode, strategy
        logical, intent(out) :: used_clone
        integer, intent(out) :: ierr
        call materialize_blob(store, object_id, dest_path, mode, strategy, &
            .false., used_clone, ierr)
    end subroutine immutable_store_materialize_blob

    subroutine immutable_store_materialize_blob_ephemeral(store, object_id, &
            dest_path, mode, strategy, used_clone, ierr)
        !! Materialize verified CAS bytes for rebuildable outputs without fsync.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id, dest_path
        integer, intent(in) :: mode, strategy
        logical, intent(out) :: used_clone
        integer, intent(out) :: ierr

        call materialize_blob(store, object_id, dest_path, mode, strategy, &
            .true., used_clone, ierr)
    end subroutine immutable_store_materialize_blob_ephemeral

    subroutine materialize_blob(store, object_id, dest_path, mode, strategy, &
            ephemeral, used_clone, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id, dest_path
        integer, intent(in) :: mode, strategy
        logical, intent(in) :: ephemeral
        logical, intent(out) :: used_clone
        integer, intent(out) :: ierr
        character(len=:), allocatable :: stage, folder
        type(status_t) :: status
        logical :: permanent

        used_clone = .false.
        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        if (.not. immutable_id_valid(object_id)) return
        if (mode < 0 .or. mode > 511 .or. strategy < &
            IMMUTABLE_MATERIALIZE_AUTO .or. strategy > &
            IMMUTABLE_MATERIALIZE_CLONE) return
        permanent = store_durable() .and. .not. ephemeral
        ierr = IMMUTABLE_IO_ERROR
        call restore_begin(trim(dest_path), folder, stage, status)
        if (.not. status%ok()) return
        call object_restore(store%root_dir, object_id, stage, mode, &
            strategy /= IMMUTABLE_MATERIALIZE_COPY, strategy == IMMUTABLE_MATERIALIZE_CLONE, &
            permanent, used_clone, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call restore_end(stage, trim(dest_path), folder, permanent, status)
        if (.not. status%ok()) then
            used_clone = .false.
            ierr = IMMUTABLE_IO_ERROR
        end if
    end subroutine materialize_blob

    subroutine immutable_store_root_set(store, owner, owner_start, reason, &
            kinds, ids, ierr, epoch)
        !! Replace one owner's reason roots atomically; repeating equal roots is a no-op.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason, kinds(:), ids(:)
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized) call lease_roots(store%root_dir, trim(owner), &
            trim(owner_start), trim(reason), kinds, ids, ierr, current)
        if (present(epoch)) epoch = current
    end subroutine immutable_store_root_set

    subroutine immutable_store_reason_release(store, owner, owner_start, reason, &
            ierr, epoch)
        !! Release only roots with this exact owner incarnation and reason.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized) call lease_roots_end(store%root_dir, trim(owner), &
            trim(owner_start), trim(reason), ierr, current)
        if (present(epoch)) epoch = current
    end subroutine immutable_store_reason_release

    subroutine immutable_store_read_lease_acquire(store, owner, owner_start, &
            reason, kind, object_id, lease, ierr, epoch)
        !! Acquire before opening/materializing an object and release this token later.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason, kind, object_id
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch

        call take(store, 'L', owner, owner_start, reason, [kind], [object_id], lease, ierr, epoch)
    end subroutine immutable_store_read_lease_acquire

    subroutine take(store, letter, owner, owner_start, reason, kinds, ids, lease, ierr, epoch)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: letter, owner, owner_start, reason, kinds(:), ids(:)
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized) call lease_take(store%root_dir, letter, trim(owner), &
            trim(owner_start), trim(reason), kinds, ids, lease%token, ierr, current)
        call begin_lease(lease, owner, owner_start, ierr)
        if (present(epoch)) epoch = current
    end subroutine take

    subroutine begin_lease(lease, owner, owner_start, ierr)
        type(immutable_lease_t), intent(inout) :: lease
        character(len=*), intent(in) :: owner, owner_start
        integer, intent(in) :: ierr

        lease%active = ierr == IMMUTABLE_OK
        lease%owner = trim(owner)
        lease%owner_start = trim(owner_start)
    end subroutine begin_lease

    subroutine immutable_store_graph_read_lease_acquire(store, owner, &
            owner_start, reason, lease, ierr, epoch)
        !! Lease every published or pending root owned by this graph identity.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized) call lease_take_graph(store%root_dir, trim(owner), &
            trim(owner_start), trim(reason), lease%token, ierr, current)
        call begin_lease(lease, owner, owner_start, ierr)
        if (present(epoch)) epoch = current
    end subroutine immutable_store_graph_read_lease_acquire

    subroutine immutable_store_publication_lease_acquire(store, owner, &
            owner_start, reason, kinds, ids, lease, ierr, epoch)
        !! Protect anticipated graph roots while payload bytes are copied outside the lock.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason
        character(len=*), intent(in) :: kinds(:), ids(:)
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch

        call take(store, 'P', owner, owner_start, reason, kinds, ids, lease, ierr, epoch)
        if (ierr /= IMMUTABLE_OK) return
        lease%store_root = store%root_dir
        lease%protected_kinds = kinds
        lease%protected_ids = ids
        call index_lease_blobs(lease)
    end subroutine immutable_store_publication_lease_acquire

    subroutine immutable_store_publication_commit(store, lease, reason, kinds, &
            ids, ierr, epoch)
        !! Atomically replace this publication lease with durable owner/reason roots.
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(inout) :: lease
        character(len=*), intent(in) :: reason, kinds(:), ids(:)
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized .and. lease%active) call lease_roots(store%root_dir, &
            lease%owner, lease%owner_start, trim(reason), kinds, ids, ierr, current, lease%token)
        if (ierr == IMMUTABLE_OK) call clear_lease_scope(lease)
        if (present(epoch)) epoch = current
    end subroutine immutable_store_publication_commit

    subroutine immutable_store_lease_release(store, lease, ierr, epoch)
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(inout) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(int64) :: current

        current = 0
        ierr = IMMUTABLE_INVALID
        if (store%initialized .and. lease%active) call lease_end(store%root_dir, &
            lease%owner, lease%owner_start, lease%token, ierr, current)
        if (ierr == IMMUTABLE_OK) call clear_lease_scope(lease)
        if (present(epoch)) epoch = current
    end subroutine immutable_store_lease_release

    logical function immutable_lease_covers_blob(store, lease, object_id) &
            result(covers)
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(in) :: lease
        character(len=*), intent(in) :: object_id

        covers = lease_covers_blob(store, lease, object_id)
    end function immutable_lease_covers_blob

    logical function lease_covers_blob(store, lease, object_id) result(covers)
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(in) :: lease
        character(len=*), intent(in) :: object_id
        integer :: slot, i

        covers = .false.
        if (.not. lease%active) return
        if (.not. allocated(lease%store_root)) return
        if (trim(lease%store_root) /= trim(store%root_dir)) return
        if (.not. allocated(lease%blob_slots)) return
        slot = lease_blob_home(object_id, size(lease%blob_slots))
        do while (lease%blob_slots(slot) /= 0)
            i = lease%blob_slots(slot)
            if (lease%protected_ids(i) == object_id) then
                covers = .true.
                return
            end if
            slot = modulo(slot, size(lease%blob_slots)) + 1
        end do
    end function lease_covers_blob

    subroutine index_lease_blobs(lease)
        type(immutable_lease_t), intent(inout) :: lease
        integer :: i, slot

        allocate (lease%blob_slots(max(1, 2*size(lease%protected_ids))))
        lease%blob_slots = 0
        do i = 1, size(lease%protected_ids)
            if (lease%protected_kinds(i) /= 'blob') cycle
            slot = lease_blob_home(lease%protected_ids(i), size(lease%blob_slots))
            do while (lease%blob_slots(slot) /= 0)
                slot = modulo(slot, size(lease%blob_slots)) + 1
            end do
            lease%blob_slots(slot) = i
        end do
    end subroutine index_lease_blobs

    pure integer function lease_blob_home(id, n) result(slot)
        character(len=*), intent(in) :: id
        integer, intent(in) :: n
        integer :: i, value

        value = 0
        do i = 1, min(7, len(id))
            value = 16*value + max(0, index('0123456789abcdef', id(i:i)) - 1)
        end do
        slot = modulo(value, n) + 1
    end function lease_blob_home

    subroutine clear_lease_scope(lease)
        type(immutable_lease_t), intent(inout) :: lease

        lease%active = .false.
        if (allocated(lease%blob_slots)) deallocate (lease%blob_slots)
        if (allocated(lease%store_root)) deallocate(lease%store_root)
        if (allocated(lease%protected_kinds)) deallocate(lease%protected_kinds)
        if (allocated(lease%protected_ids)) deallocate(lease%protected_ids)
    end subroutine clear_lease_scope

    subroutine immutable_store_file_info(store, object_id, size_bytes, &
            mtime_ns, inode, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: object_id
        integer(int64), intent(out) :: size_bytes, mtime_ns, inode
        integer, intent(out) :: ierr
        type(file_info_t) :: info

        ierr = IMMUTABLE_INVALID
        if (store%initialized) &
            call object_info(store%root_dir, IMMUTABLE_BLOB, object_id, info, ierr)
        size_bytes = info%size
        mtime_ns = info%modified
        inode = info%id
    end subroutine immutable_store_file_info

    subroutine immutable_store_hash_file(path, digest, ierr)
        character(len=*), intent(in) :: path
        character(len=HASH_LEN), intent(out) :: digest
        integer, intent(out) :: ierr
        type(file_t) :: file
        type(status_t) :: status

        digest = ''
        ierr = IMMUTABLE_IO_ERROR
        call file_open(file, trim(path), OPEN_READ, status)
        if (.not. status%ok()) return
        call file_hash(file, digest, ierr)
        call file_close(file, status)
    end subroutine immutable_store_hash_file

end module fortsched_immutable_store
