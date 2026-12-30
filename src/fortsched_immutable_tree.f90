module fortsched_immutable_tree
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_system, only: file_set_permissions, folder_create, folder_remove_tree, folder_sync
    use fortsched_immutable_store, only: immutable_store_t, IMMUTABLE_OK, &
        IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID, IMMUTABLE_UNSUPPORTED, &
        IMMUTABLE_MATERIALIZE_AUTO, IMMUTABLE_MATERIALIZE_COPY, &
        IMMUTABLE_MATERIALIZE_CLONE, immutable_lease_t, &
        immutable_store_read_lease_acquire, immutable_store_lease_release
    use fortsched_immutable_manifest, only: immutable_tree_entry_t, IMMUTABLE_BLOB, &
        IMMUTABLE_TREE, immutable_entries_canonical, &
        immutable_manifest_encode, immutable_manifest_parse, &
        immutable_id_valid
    use fortsched_immutable_batch, only: immutable_batch_t, immutable_batch_covers
    use fortsched_store_files, only: store_durable
    use fortsched_store_objects, only: object_check, object_put_text, object_renew, object_restore, &
        object_text, restore_begin, restore_end
    implicit none
    private

    integer, parameter :: HASH_LEN = 64
    integer, parameter :: DEFAULT_DIR_MODE = int(o'755'), PRIVATE_DIR_MODE = int(o'700')
    integer, parameter :: DEEPEST = 128            ! trees within trees

    public :: immutable_store_put_tree, immutable_store_verify_tree
    public :: immutable_store_verify_entries
    public :: immutable_store_materialize_tree

contains

    !! A committed verified_by batch vouches for the blobs it published or
    !! verified, which are then not read again; all other children are.
    subroutine immutable_store_put_tree(store, entries, tree_id, ierr, &
            verified_by)
        type(immutable_store_t), intent(in) :: store
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        character(len=HASH_LEN), intent(out) :: tree_id
        integer, intent(out) :: ierr
        type(immutable_batch_t), intent(in), optional :: verified_by
        type(immutable_tree_entry_t), allocatable :: sorted(:)
        character(len=:), allocatable :: manifest

        tree_id = ''
        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        call immutable_entries_canonical(entries, sorted, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call verify_children(store%root_dir, sorted, 0, ierr, verified_by)
        if (ierr /= IMMUTABLE_OK) return
        call immutable_manifest_encode(sorted, manifest)
        tree_id = sha256_string(manifest)
        ! No lease: a tree that is there counts as used now instead.
        call object_check(store%root_dir, IMMUTABLE_TREE, tree_id, ierr)
        if (ierr == IMMUTABLE_OK) &
            call object_renew(store%root_dir, IMMUTABLE_TREE, tree_id, ierr)
        if (ierr /= IMMUTABLE_OK) &
            call object_put_text(store%root_dir, IMMUTABLE_TREE, tree_id, manifest, ierr)
    end subroutine immutable_store_put_tree

    logical function vouched(object_id, verified_by)
        character(len=*), intent(in) :: object_id
        type(immutable_batch_t), intent(in), optional :: verified_by

        vouched = .false.
        if (present(verified_by)) vouched = immutable_batch_covers(verified_by, &
            object_id)
    end function vouched

    subroutine immutable_store_verify_tree(store, tree_id, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: tree_id
        integer, intent(out) :: ierr

        ierr = IMMUTABLE_INVALID
        if (store%initialized) call verify_tree(store%root_dir, tree_id, 0, ierr)
    end subroutine immutable_store_verify_tree

    subroutine immutable_store_verify_entries(store, entries, ierr)
        !! Verify the complete graph referenced by an already authenticated
        !! manifest. The caller remains responsible for authenticating its root.
        type(immutable_store_t), intent(in) :: store
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        integer, intent(out) :: ierr

        ierr = IMMUTABLE_INVALID
        if (store%initialized) call verify_children(store%root_dir, entries, 0, ierr)
    end subroutine immutable_store_verify_entries

    recursive subroutine verify_tree(root, tree_id, depth, ierr, verified_by)
        character(len=*), intent(in) :: root, tree_id
        integer, intent(in) :: depth
        integer, intent(out) :: ierr
        type(immutable_batch_t), intent(in), optional :: verified_by
        type(immutable_tree_entry_t), allocatable :: entries(:)

        call read_tree(root, tree_id, depth, entries, ierr)
        if (ierr == IMMUTABLE_OK) &
            call verify_children(root, entries, depth, ierr, verified_by)
    end subroutine verify_tree

    subroutine read_tree(root, tree_id, depth, entries, ierr)
        character(len=*), intent(in) :: root, tree_id
        integer, intent(in) :: depth
        type(immutable_tree_entry_t), allocatable, intent(out) :: entries(:)
        integer, intent(out) :: ierr
        character(len=:), allocatable :: text

        ierr = IMMUTABLE_INVALID
        if (depth > DEEPEST) return
        call object_text(root, IMMUTABLE_TREE, tree_id, text, ierr)
        if (ierr == IMMUTABLE_OK) call immutable_manifest_parse(text, entries, ierr)
    end subroutine read_tree

    recursive subroutine verify_children(root, entries, depth, ierr, verified_by)
        character(len=*), intent(in) :: root
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        integer, intent(in) :: depth
        integer, intent(out) :: ierr
        type(immutable_batch_t), intent(in), optional :: verified_by
        integer :: i

        ierr = IMMUTABLE_OK
        do i = 1, size(entries)
            select case (entries(i)%kind)
            case (IMMUTABLE_BLOB)
                if (vouched(entries(i)%object_id, verified_by)) cycle
                call object_check(root, IMMUTABLE_BLOB, entries(i)%object_id, ierr)
            case (IMMUTABLE_TREE)
                call verify_tree(root, entries(i)%object_id, depth + 1, ierr, verified_by)
            case default
                ierr = IMMUTABLE_INVALID
            end select
            if (ierr /= IMMUTABLE_OK) return
        end do
    end subroutine verify_children

    subroutine immutable_store_materialize_tree(store, tree_id, dest_path, &
            strategy, used_clone, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: tree_id, dest_path
        integer, intent(in) :: strategy
        logical, intent(out) :: used_clone
        integer, intent(out) :: ierr
        character(len=:), allocatable :: folder, stage
        type(status_t) :: status, removed
        type(immutable_lease_t) :: read_lease
        integer :: lease_status

        used_clone = .false.
        ierr = IMMUTABLE_INVALID
        if (.not. store%initialized) return
        if (.not. immutable_id_valid(tree_id)) return
        if (strategy < IMMUTABLE_MATERIALIZE_AUTO .or. &
            strategy > IMMUTABLE_MATERIALIZE_CLONE) return
        call immutable_store_read_lease_acquire(store, 'fx-materialize', &
            store%writer_start, 'tree-materialize', 'tree', tree_id, &
            read_lease, lease_status)
        ! A reader without write permission has no lease. A collection during the
        ! copy is then found by the hash checks, and dest is not published.
        if (lease_status /= IMMUTABLE_OK .and. &
            lease_status /= IMMUTABLE_UNSUPPORTED) then
            ierr = IMMUTABLE_IO_ERROR
            return
        end if
        ierr = IMMUTABLE_IO_ERROR
        call restore_begin(trim(dest_path), folder, stage, status)
        if (status%ok()) then
            call restore_tree(store%root_dir, tree_id, stage, DEFAULT_DIR_MODE, strategy, 0, &
                used_clone, ierr)
            if (ierr /= IMMUTABLE_OK) then
                call folder_remove_tree(stage, removed)
            else
                call restore_end(stage, trim(dest_path), folder, store_durable(), status)
                if (.not. status%ok()) ierr = IMMUTABLE_IO_ERROR
            end if
        end if
        if (.not. read_lease%active) return
        call immutable_store_lease_release(store, read_lease, lease_status)
        if (lease_status /= IMMUTABLE_OK) ierr = IMMUTABLE_IO_ERROR
    end subroutine immutable_store_materialize_tree

    recursive subroutine restore_tree(root, tree_id, path, mode, strategy, depth, &
            used_clone, ierr)
        !! Writes the tree to the new folder `path`, which nobody else sees yet.
        character(len=*), intent(in) :: root, tree_id, path
        integer, intent(in) :: mode, strategy, depth
        logical, intent(out) :: used_clone
        integer, intent(out) :: ierr
        type(immutable_tree_entry_t), allocatable :: entries(:)
        type(status_t) :: status
        logical :: child_clone
        integer :: i

        used_clone = .false.
        call read_tree(root, tree_id, depth, entries, ierr)
        if (ierr /= IMMUTABLE_OK) return
        call folder_create(path, status, permissions=PRIVATE_DIR_MODE)
        if (.not. status%ok()) ierr = IMMUTABLE_IO_ERROR
        do i = 1, size(entries)
            if (ierr /= IMMUTABLE_OK) return
            if (entries(i)%kind == IMMUTABLE_TREE) then
                call restore_tree(root, entries(i)%object_id, path//'/'//entries(i)%path, &
                    entries(i)%mode, strategy, depth + 1, child_clone, ierr)
            else
                call object_restore(root, entries(i)%object_id, path//'/'//entries(i)%path, &
                    entries(i)%mode, strategy /= IMMUTABLE_MATERIALIZE_COPY, &
                    strategy == IMMUTABLE_MATERIALIZE_CLONE, store_durable(), child_clone, ierr)
            end if
            used_clone = used_clone .or. child_clone
        end do
        if (ierr /= IMMUTABLE_OK) return
        if (store_durable()) call folder_sync(path, status)
        if (status%ok()) call file_set_permissions(path, mode, status)
        if (.not. status%ok()) ierr = IMMUTABLE_IO_ERROR
    end subroutine restore_tree

end module fortsched_immutable_tree
