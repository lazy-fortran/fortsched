module fortsched_immutable_batch
    !! Many blobs at once, for the price of making the disk permanent twice.
    !!
    !! Each input is read once: its content is hashed while it is copied beside
    !! its place, and refused if it is not the one that was announced. The batch
    !! then makes all copies permanent, gives them their names, and makes the
    !! names permanent. So a name never stands for content that a power failure
    !! can still damage. Trees and roots may refer to the objects only after a
    !! successful commit. What a crash before that leaves behind is cleaned up
    !! later.
    !!
    !! Where the system cannot make a whole disk permanent, each copy is made
    !! permanent by itself.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_map, only: str_map_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, disk_sync, file_close, file_open, file_remove, &
        folder_sync, system_can, CAN_SYNC_DISK, OPEN_READ
    use fortsched_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID
    use fortsched_immutable_manifest, only: immutable_id_valid, IMMUTABLE_BLOB
    use fortsched_immutable_store, only: immutable_store_t, immutable_lease_t, &
        immutable_lease_covers_blob
    use fortsched_store_files, only: store_durable
    use fortsched_store_objects, only: object_check, object_folder, object_publish, object_renew, &
        object_stage_file
    implicit none
    private

    type, public :: immutable_batch_t
        private
        character(len=:), allocatable :: root       ! while the batch is open
        !! Everything that was copied or found in the store: hash -> the number
        !! of its copy in `stages`, or 0.
        type(str_map_t) :: ids
        type(string_list_t) :: stages, stage_ids
        logical :: committed = .false.
    end type immutable_batch_t

    public :: immutable_batch_begin, immutable_batch_put_open
    public :: immutable_batch_put_file, immutable_batch_commit
    public :: immutable_batch_end, immutable_batch_covers

contains

    subroutine immutable_batch_begin(store, batch, ierr)
        type(immutable_store_t), intent(in) :: store
        type(immutable_batch_t), intent(inout) :: batch
        integer, intent(out) :: ierr

        call immutable_batch_end(batch)
        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        batch%root = store%root_dir
        ierr = IMMUTABLE_OK
    end subroutine immutable_batch_begin

    !! Add the content of an open file under object_id. An object the store
    !! already holds is checked without reading the file and, unless leased,
    !! counts as used now. The optional publication lease must cover object_id,
    !! as for put_blob.
    subroutine immutable_batch_put_open(store, batch, file, object_id, ierr, &
            protected_by)
        type(immutable_store_t), intent(in) :: store
        type(immutable_batch_t), intent(inout) :: batch
        type(file_t), intent(in) :: file
        character(len=*), intent(in) :: object_id
        integer, intent(out) :: ierr
        type(immutable_lease_t), intent(in), optional :: protected_by
        character(len=:), allocatable :: stage

        ierr = IMMUTABLE_INVALID
        if (.not. allocated(batch%root) .or. batch%committed) return
        if (.not. immutable_id_valid(object_id)) return
        if (present(protected_by)) then
            if (.not. immutable_lease_covers_blob(store, protected_by, &
                object_id)) return
        end if
        if (batch%ids%has(object_id)) then
            ierr = IMMUTABLE_OK
            return
        end if
        call object_check(batch%root, IMMUTABLE_BLOB, object_id, ierr)
        ! A publication lease already protects the object until root publication.
        if (ierr == IMMUTABLE_OK .and. .not. present(protected_by)) &
            call object_renew(batch%root, IMMUTABLE_BLOB, object_id, ierr)
        if (ierr == IMMUTABLE_OK) then
            call batch%ids%set(object_id, 0_int64)
            return
        end if
        call object_stage_file(batch%root, object_id, file, &
            store_durable() .and. .not. system_can(CAN_SYNC_DISK), stage, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call batch%stages%push(stage)
        call batch%stage_ids%push(object_id)
        call batch%ids%set(object_id, int(batch%stages%n, int64))
    end subroutine immutable_batch_put_open

    subroutine immutable_batch_put_file(store, batch, path, object_id, ierr, &
            protected_by)
        type(immutable_store_t), intent(in) :: store
        type(immutable_batch_t), intent(inout) :: batch
        character(len=*), intent(in) :: path, object_id
        integer, intent(out) :: ierr
        type(immutable_lease_t), intent(in), optional :: protected_by
        type(file_t) :: file
        type(status_t) :: status

        ierr = IMMUTABLE_IO_ERROR
        call file_open(file, trim(path), OPEN_READ, status, follow=.false.)
        if (.not. status%ok()) return
        call immutable_batch_put_open(store, batch, file, object_id, ierr, protected_by)
        call file_close(file, status)
    end subroutine immutable_batch_put_file

    !! Publish everything. Only after IMMUTABLE_OK may callers reference batch
    !! objects from a tree.
    subroutine immutable_batch_commit(store, batch, ierr)
        type(immutable_store_t), intent(in) :: store
        type(immutable_batch_t), intent(inout) :: batch
        integer, intent(out) :: ierr
        type(status_t) :: status
        integer :: i, code

        ierr = IMMUTABLE_INVALID
        if (.not. allocated(batch%root) .or. batch%committed) return
        ierr = IMMUTABLE_OK
        if (batch%stages%n > 0) then
            if (store_durable() .and. system_can(CAN_SYNC_DISK)) &
                call disk_sync(batch%root, status)
            if (.not. status%ok()) then
                ierr = IMMUTABLE_IO_ERROR
                return
            end if
            do i = 1, batch%stages%n
                associate (id => batch%stage_ids%items(i)%s, stage => batch%stages%items(i)%s)
                    call object_publish(batch%root, IMMUTABLE_BLOB, id, stage, .false., code)
                end associate
                if (code /= IMMUTABLE_OK) ierr = code
            end do
            ! names from before a failure too: later batches find these objects
            if (store_durable()) call sync_names(batch, status)
            if (.not. status%ok()) ierr = IMMUTABLE_IO_ERROR
        end if
        batch%committed = ierr == IMMUTABLE_OK
    end subroutine immutable_batch_commit

    subroutine sync_names(batch, status)
        type(immutable_batch_t), intent(in) :: batch
        type(status_t), intent(out) :: status
        type(str_map_t) :: done
        integer :: i

        if (system_can(CAN_SYNC_DISK)) then
            call disk_sync(batch%root, status)
            return
        end if
        do i = 1, batch%stage_ids%n
            associate (shard => batch%stage_ids%items(i)%s(1:2))
                if (done%has(shard)) cycle
                call done%set(shard, 1_int64)
                call folder_sync(object_folder(batch%root, IMMUTABLE_BLOB)//'/'//shard, status)
            end associate
            if (.not. status%ok()) return
        end do
        call folder_sync(object_folder(batch%root, IMMUTABLE_BLOB), status)
    end subroutine sync_names

    !! Copies of a batch without commit are removed.
    subroutine immutable_batch_end(batch)
        type(immutable_batch_t), intent(inout) :: batch
        type(immutable_batch_t) :: empty
        type(status_t) :: status
        integer :: i

        if (.not. batch%committed) then
            do i = 1, batch%stages%n
                call file_remove(batch%stages%items(i)%s, status)
            end do
        end if
        batch = empty
    end subroutine immutable_batch_end

    !! True when a successfully committed batch published or verified
    !! object_id, so that it is durable and needs no further verification.
    logical function immutable_batch_covers(batch, object_id) result(covers)
        type(immutable_batch_t), intent(in) :: batch
        character(len=*), intent(in) :: object_id

        covers = batch%committed .and. batch%ids%has(object_id)
    end function immutable_batch_covers

end module fortsched_immutable_batch
