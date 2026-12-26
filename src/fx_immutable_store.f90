module fx_immutable_store
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_size_t, &
        c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_open, &
        name_resolve, system_process_id, OPEN_READ
    use fx_store_files, only: store_durable, store_folder
    use fx_store_objects, only: file_hash, object_check, object_folder, object_info, &
        object_path, object_put_file, object_renew, object_restore, restore_begin, restore_end
    use fx_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, &
        IMMUTABLE_INVALID, IMMUTABLE_MISSING, IMMUTABLE_CORRUPT, &
        IMMUTABLE_UNSUPPORTED
    use fx_immutable_manifest, only: immutable_id_valid, &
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


    interface
        integer(c_int) function c_lease_update(root, operation, owner, start, &
                reason, token, kind, object_id, roots, out_token, &
                out_capacity, epoch) bind(C, name='fx_immutable_lease_update')
            import :: c_char, c_int, c_long_long, c_size_t
            character(kind=c_char), intent(in) :: root(*), owner(*), start(*)
            integer(c_int), value :: operation
            character(kind=c_char), intent(in) :: reason(*), token(*)
            character(kind=c_char), intent(in) :: kind(*), object_id(*), roots(*)
            character(kind=c_char), intent(out) :: out_token(*)
            integer(c_size_t), value :: out_capacity
            integer(c_long_long), intent(out) :: epoch
        end function c_lease_update
    end interface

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
        integer(c_long_long) :: current_epoch
        character(kind=c_char) :: ignored(256)
        character(len=:), allocatable :: roots

        current_epoch = 0_c_long_long
        call build_root_rows(kinds, ids, roots, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call lease_update(store, 1, owner, owner_start, reason, '', '', '', &
            roots, ignored, current_epoch, ierr)
        if (present(epoch)) epoch = int(current_epoch, int64)
    end subroutine immutable_store_root_set

    subroutine immutable_store_reason_release(store, owner, owner_start, reason, &
            ierr, epoch)
        !! Release only roots with this exact owner incarnation and reason.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(c_long_long) :: current_epoch
        character(kind=c_char) :: ignored(1)

        current_epoch = 0_c_long_long
        call lease_update(store, 2, owner, owner_start, reason, '', '', '', '', &
            ignored, current_epoch, ierr)
        if (ierr == IMMUTABLE_MISSING) ierr = IMMUTABLE_OK
        if (present(epoch)) epoch = int(current_epoch, int64)
    end subroutine immutable_store_reason_release

    subroutine immutable_store_read_lease_acquire(store, owner, owner_start, &
            reason, kind, object_id, lease, ierr, epoch)
        !! Acquire before opening/materializing an object and release this token later.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason, kind, object_id
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch

        call acquire_lease(store, 3, owner, owner_start, reason, kind, object_id, &
            lease, ierr, epoch)
    end subroutine immutable_store_read_lease_acquire

    subroutine immutable_store_graph_read_lease_acquire(store, owner, &
            owner_start, reason, lease, ierr, epoch)
        !! Lease every published or pending root owned by this graph identity.
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: owner, owner_start, reason
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch

        call acquire_lease(store, 7, owner, owner_start, reason, '', '', &
            lease, ierr, epoch)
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
        character(kind=c_char) :: ignored(256)
        integer(c_long_long) :: current_epoch
        character(len=:), allocatable :: roots

        lease%active = .false.
        current_epoch = 0_c_long_long
        call build_root_rows(kinds, ids, roots, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call lease_update(store, 5, owner, owner_start, reason, '', '', '', &
            roots, ignored, current_epoch, ierr)
        if (ierr == IMMUTABLE_OK) then
            lease%owner = trim(owner)
            lease%owner_start = trim(owner_start)
            lease%token = from_c_text(ignored)
            lease%store_root = store%root_dir
            lease%protected_kinds = kinds
            lease%protected_ids = ids
            call index_lease_blobs(lease)
            lease%active = .true.
        end if
        if (present(epoch)) epoch = int(current_epoch, int64)
    end subroutine immutable_store_publication_lease_acquire

    subroutine immutable_store_publication_commit(store, lease, reason, kinds, &
            ids, ierr, epoch)
        !! Atomically replace this publication lease with durable owner/reason roots.
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(inout) :: lease
        character(len=*), intent(in) :: reason, kinds(:), ids(:)
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(c_long_long) :: current_epoch
        character(kind=c_char) :: ignored(1)
        character(len=:), allocatable :: roots

        ierr = IMMUTABLE_INVALID
        if (.not. lease%active) return
        call build_root_rows(kinds, ids, roots, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call lease_update(store, 6, lease%owner, lease%owner_start, reason, &
            lease%token, '', '', roots, ignored, current_epoch, ierr)
        if (ierr == IMMUTABLE_OK) then
            lease%active = .false.
            call clear_lease_scope(lease)
        end if
        if (present(epoch)) epoch = int(current_epoch, int64)
    end subroutine immutable_store_publication_commit

    subroutine immutable_store_lease_release(store, lease, ierr, epoch)
        type(immutable_store_t), intent(in) :: store
        type(immutable_lease_t), intent(inout) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(c_long_long) :: current_epoch
        character(kind=c_char) :: ignored(1)

        ierr = IMMUTABLE_INVALID
        if (.not. lease%active) return
        call lease_update(store, 4, lease%owner, lease%owner_start, '', &
            lease%token, '', '', '', ignored, current_epoch, ierr)
        if (ierr == IMMUTABLE_OK) then
            lease%active = .false.
            call clear_lease_scope(lease)
        end if
        if (present(epoch)) epoch = int(current_epoch, int64)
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

        if (allocated(lease%blob_slots)) deallocate (lease%blob_slots)
        if (allocated(lease%store_root)) deallocate(lease%store_root)
        if (allocated(lease%protected_kinds)) deallocate(lease%protected_kinds)
        if (allocated(lease%protected_ids)) deallocate(lease%protected_ids)
    end subroutine clear_lease_scope

    subroutine acquire_lease(store, operation, owner, owner_start, reason, &
            kind, object_id, lease, ierr, epoch)
        type(immutable_store_t), intent(in) :: store
        integer, intent(in) :: operation
        character(len=*), intent(in) :: owner, owner_start, reason, kind, object_id
        type(immutable_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        integer(int64), intent(out), optional :: epoch
        integer(c_long_long) :: current_epoch
        character(kind=c_char) :: token(256)

        lease%active = .false.
        call lease_update(store, operation, owner, owner_start, reason, '', kind, &
            object_id, '', token, current_epoch, ierr)
        if (ierr == IMMUTABLE_OK) then
            lease%owner = trim(owner)
            lease%owner_start = trim(owner_start)
            lease%token = from_c_text(token)
            lease%active = .true.
        end if
        if (present(epoch)) epoch = int(current_epoch, int64)
    end subroutine acquire_lease

    subroutine lease_update(store, operation, owner, owner_start, reason, token, &
            kind, object_id, roots, out_token, epoch, ierr)
        type(immutable_store_t), intent(in) :: store
        integer, intent(in) :: operation
        character(len=*), intent(in) :: owner, owner_start, reason, token
        character(len=*), intent(in) :: kind, object_id, roots
        character(kind=c_char), intent(out) :: out_token(*)
        integer(c_long_long), intent(out) :: epoch
        integer, intent(out) :: ierr
        character(kind=c_char), allocatable :: c_root(:), c_owner(:), c_start(:)
        character(kind=c_char), allocatable :: c_reason(:), c_token(:), c_kind(:)
        character(kind=c_char), allocatable :: c_id(:), c_roots(:)
        integer(c_int) :: status

        ierr = IMMUTABLE_INVALID
        epoch = 0_c_long_long
        if (.not. store%initialized) return
        call to_c_text(store%root_dir, c_root)
        call to_c_text(owner, c_owner)
        call to_c_text(owner_start, c_start)
        call to_c_text(reason, c_reason)
        call to_c_text(token, c_token)
        call to_c_text(kind, c_kind)
        call to_c_text(object_id, c_id)
        call to_c_text(roots, c_roots)
        status = c_lease_update(c_root, int(operation, c_int), c_owner, c_start, &
            c_reason, c_token, c_kind, c_id, c_roots, out_token, &
            int(256, c_size_t), epoch)
        ierr = IMMUTABLE_IO_ERROR
        if (status == 0_c_int) ierr = IMMUTABLE_OK
        if (status == 1_c_int) ierr = IMMUTABLE_MISSING
        if (status == -2_c_int) ierr = IMMUTABLE_CORRUPT
        ! This user may not write lease records in the store.
        if (status == -3_c_int) ierr = IMMUTABLE_UNSUPPORTED
    end subroutine lease_update

    subroutine build_root_rows(kinds, ids, roots, ierr)
        character(len=*), intent(in) :: kinds(:), ids(:)
        character(len=:), allocatable, intent(out) :: roots
        integer, intent(out) :: ierr
        integer :: i, n, width, pos

        roots = ''
        ierr = IMMUTABLE_INVALID
        if (size(kinds) /= size(ids)) return
        n = 0
        do i = 1, size(kinds)
            if (len_trim(kinds(i)) == 0) return
            if (len_trim(kinds(i)) > 255) return
            if (.not. immutable_id_valid(ids(i))) return
            width = len_trim(kinds(i)) + len_trim(ids(i)) + 2
            if (n > huge(n) - width) return
            n = n + width
        end do
        if (n == 0) return
        deallocate(roots)
        allocate(character(len=n) :: roots)
        pos = 1
        do i = 1, size(kinds)
            width = len_trim(kinds(i)) + len_trim(ids(i)) + 2
            roots(pos:pos + width - 1) = &
                trim(kinds(i))//':'//trim(ids(i))//achar(10)
            pos = pos + width
        end do
        ierr = IMMUTABLE_OK
    end subroutine build_root_rows

    function from_c_text(bytes) result(text)
        character(kind=c_char), intent(in) :: bytes(:)
        character(len=:), allocatable :: text
        integer :: i, n

        n = 0
        do i = 1, size(bytes)
            if (bytes(i) == c_null_char) exit
            n = n + 1
        end do
        allocate(character(len=n) :: text)
        do i = 1, n
            text(i:i) = bytes(i)
        end do
    end function from_c_text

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


    subroutine to_c_text(text, c_string)
        character(len=*), intent(in) :: text
        character(kind=c_char), allocatable, intent(out) :: c_string(:)
        integer :: i, n
        n = len_trim(text)
        allocate(c_string(n + 1))
        do i = 1, n
            c_string(i) = char(iachar(text(i:i)), kind=c_char)
        end do
        c_string(n + 1) = c_null_char
    end subroutine to_c_text

end module fx_immutable_store
