module fortsched_store_objects
    !! The objects of the store: files of any content (blobs) and lists of such
    !! files (trees), in <root>/blobs/sha256/<ab>/<hash> and
    !! <root>/trees/sha256/<ab>/<hash>.
    !!
    !! Content. The name of an object is the hash of its content, and whoever
    !! reads one checks it. So a damaged object is never used, whatever damaged
    !! it, and storing the same content again replaces it.
    !!
    !! Crash. An object is written under another name beside its place, made
    !! permanent if the store is durable, and then renamed. So it is there as a
    !! whole or not at all.
    !!
    !! Other programs. Whoever may write in the store may damage it. Only the
    !! permissions of the operating system protect against that.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_stream_t, sha256_stream_final, sha256_stream_init, &
        sha256_stream_release, sha256_stream_update, sha256_string
    use fortstd_map, only: int_map_t
    use fortstd_parallel, only: lock_t, lock_give, lock_take
    use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_info_t, file_close, file_copy, file_info, &
        file_open, file_read_at, file_remove, file_set_modified, file_set_permissions, &
        file_sync, file_write_at, folder_create, folder_exists, folder_remove_tree, &
        folder_sync, name_rename, random_name, time_now, &
        KIND_FILE, MUST_CREATE, OPEN_READ, OPEN_READ_WRITE, OPEN_WRITE
    use fortsched_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID, &
        IMMUTABLE_MISSING, IMMUTABLE_CORRUPT, IMMUTABLE_UNSUPPORTED
    use fortsched_immutable_manifest, only: immutable_id_valid, IMMUTABLE_BLOB, IMMUTABLE_TREE
    use fortsched_store_files, only: store_durable, store_folder
    implicit none
    private

    public :: object_folder, object_path, object_check, object_info, object_text, object_renew
    public :: object_put_file, object_put_text, object_stage_file, object_publish
    public :: object_restore, file_hash, restore_begin, restore_end

    integer, parameter :: ID_LEN = 64
    integer, parameter :: READ_ONLY = int(o'444'), PRIVATE_FILE = int(o'600'), &
        ANYONE_WRITES = int(o'222')
    integer(int64), parameter :: BLOCK = 1048576_int64

    !! Hashes of files that did not change since they were read. A change shows
    !! in the time of the last change, which no program can set.
    type :: known_hash_t
        type(file_info_t) :: info
        character(len=ID_LEN) :: digest = ''
    end type known_hash_t
    integer, parameter :: MOST_KNOWN = 131072
    type(lock_t), save :: lock
    type(int_map_t), save :: places                 ! number of the file -> known
    type(known_hash_t), allocatable, save :: known(:)
    integer, save :: n_known = 0

contains

    pure function object_folder(root, kind) result(path)
        character(len=*), intent(in) :: root
        integer, intent(in) :: kind
        character(len=len(root) + 13) :: path

        path = root//'/blobs/sha256'
        if (kind == IMMUTABLE_TREE) path = root//'/trees/sha256'
    end function object_folder

    pure function object_path(root, kind, id) result(path)
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        character(len=len(root) + 17 + ID_LEN) :: path

        path = object_folder(root, kind)//'/'//id(1:2)//'/'//id
    end function object_path

    ! reading

    subroutine object_open(root, kind, id, file, code)
        !! Its content is not checked yet.
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        type(file_t), intent(out) :: file
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status

        code = IMMUTABLE_INVALID
        if (.not. immutable_id_valid(id)) return
        call file_open(file, object_path(root, kind, id), OPEN_READ, status, follow=.false.)
        code = IMMUTABLE_CORRUPT
        if (status%code == STD_ERR_NOT_FOUND) code = IMMUTABLE_MISSING
        if (.not. status%ok()) return
        call file_info(file, info, status)
        ! what can still be written is not finished
        if (status%ok() .and. info%kind == KIND_FILE .and. &
            iand(info%permissions, ANYONE_WRITES) == 0) then
            code = IMMUTABLE_OK
        else
            call file_close(file, status)
        end if
    end subroutine object_open

    subroutine object_check(root, kind, id, code)
        !! Whether the object is there with the right content.
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        integer, intent(out) :: code
        type(file_info_t) :: info

        call object_info(root, kind, id, info, code)
    end subroutine object_check

    subroutine object_info(root, kind, id, info, code)
        !! Of an object with the right content.
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        type(file_info_t), intent(out) :: info
        integer, intent(out) :: code
        type(file_t) :: file
        type(status_t) :: status
        character(len=ID_LEN) :: digest

        call object_open(root, kind, id, file, code)
        if (code /= IMMUTABLE_OK) return
        call file_hash(file, digest, code)
        if (code == IMMUTABLE_OK .and. digest /= id) code = IMMUTABLE_CORRUPT
        if (code == IMMUTABLE_OK) then
            call file_info(file, info, status)
            if (.not. status%ok()) code = IMMUTABLE_IO_ERROR
        end if
        call file_close(file, status)
    end subroutine object_info

    subroutine object_text(root, kind, id, text, code)
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: code
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        integer(int64) :: got

        call object_open(root, kind, id, file, code)
        if (code /= IMMUTABLE_OK) return
        code = IMMUTABLE_IO_ERROR
        call file_info(file, info, status)
        if (status%ok()) then
            allocate (character(len=info%size) :: text)
            call file_read_at(file, 0_int64, text, info%size, got, status)
            if (status%ok()) then
                code = IMMUTABLE_CORRUPT
                if (got == info%size .and. sha256_string(text) == id) code = IMMUTABLE_OK
            end if
        end if
        call file_close(file, status)
    end subroutine object_text

    subroutine file_hash(file, digest, code, was_known)
        !! `was_known` tells that the content did not have to be read.
        type(file_t), intent(in) :: file
        character(len=ID_LEN), intent(out) :: digest
        integer, intent(out) :: code
        logical, intent(out), optional :: was_known
        type(file_info_t) :: before, after
        type(status_t) :: status

        digest = ''
        code = IMMUTABLE_IO_ERROR
        if (present(was_known)) was_known = .false.
        call file_info(file, before, status)
        if (.not. status%ok() .or. before%kind /= KIND_FILE) return
        call recall(before, digest)
        if (digest /= '') then
            code = IMMUTABLE_OK
            if (present(was_known)) was_known = .true.
            return
        end if
        call read_and_hash(file, digest, status)
        if (.not. status%ok() .or. digest == '') return
        code = IMMUTABLE_OK
        call file_info(file, after, status)
        if (status%ok() .and. unchanged(before, after)) call remember(after, digest)
    end subroutine file_hash

    subroutine read_and_hash(file, digest, status, copy)
        !! With `copy` everything that is read is written there too.
        type(file_t), intent(in) :: file
        character(len=ID_LEN), intent(out) :: digest
        type(status_t), intent(out) :: status
        type(file_t), intent(in), optional :: copy
        character(len=1), allocatable :: bytes(:)
        type(sha256_stream_t) :: stream
        integer(int64) :: done, got

        digest = ''
        allocate (bytes(BLOCK))
        call sha256_stream_init(stream)
        done = 0
        do
            call file_read_at(file, done, bytes, BLOCK, got, status)
            if (.not. status%ok()) exit
            call sha256_stream_update(stream, bytes, int(got))
            if (present(copy)) call file_write_at(copy, done, bytes, got, status)
            if (.not. status%ok() .or. got < BLOCK) exit
            done = done + got
        end do
        if (status%ok()) then
            digest = sha256_stream_final(stream)
        else
            call sha256_stream_release(stream)
        end if
    end subroutine read_and_hash

    pure logical function unchanged(a, b)
        type(file_info_t), intent(in) :: a, b

        unchanged = a%id == b%id .and. a%device == b%device .and. a%size == b%size .and. &
            a%modified == b%modified .and. a%changed == b%changed
    end function unchanged

    subroutine recall(info, digest)
        type(file_info_t), intent(in) :: info
        character(len=ID_LEN), intent(out) :: digest
        integer(int64) :: place

        digest = ''
        call lock_take(lock)
        if (places%get(info%id, place)) then
            if (unchanged(known(place)%info, info)) digest = known(place)%digest
        end if
        call lock_give(lock)
    end subroutine recall

    subroutine remember(info, digest)
        type(file_info_t), intent(in) :: info
        character(len=*), intent(in) :: digest
        type(known_hash_t), allocatable :: grown(:)
        type(int_map_t) :: none
        integer(int64) :: place

        call lock_take(lock)
        if (n_known == MOST_KNOWN) then
            places = none
            n_known = 0
        end if
        if (.not. allocated(known)) allocate (known(1024))
        if (n_known == size(known)) then
            allocate (grown(2*n_known))
            grown(:n_known) = known
            call move_alloc(grown, known)
        end if
        if (.not. places%get(info%id, place)) then
            n_known = n_known + 1
            place = n_known
            call places%set(info%id, place)
        end if
        known(place)%info = info
        known(place)%digest = digest
        call lock_give(lock)
    end subroutine remember

    ! writing

    subroutine new_stage(folder, path, status)
        !! A name for something unfinished, which cleaning up recognizes.
        character(len=*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status

        call random_name(path, status)
        path = folder//'/.fx-owned-'//path
    end subroutine new_stage

    subroutine stage_beside(root, kind, id, stage, code)
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        character(len=:), allocatable, intent(out) :: stage
        integer, intent(out) :: code
        character(len=:), allocatable :: folder
        type(status_t) :: status

        folder = object_folder(root, kind)//'/'//id(1:2)
        if (.not. folder_exists(folder)) then
            ! made permanent together with the names in it, by object_publish or the batch
            call folder_create(folder, status)
            ! another program was faster, or the folder above is missing
            if (.not. status%ok()) call store_folder(folder, status)
        end if
        if (status%ok()) call new_stage(folder, stage, status)
        code = merge(IMMUTABLE_OK, IMMUTABLE_IO_ERROR, status%ok())
    end subroutine stage_beside

    subroutine object_stage_file(root, id, source, permanent, stage, code)
        !! Copies the blob to `stage` beside its place. IMMUTABLE_INVALID if the
        !! content of `source` is not the one that `id` names.
        character(len=*), intent(in) :: root, id
        type(file_t), intent(in) :: source
        logical, intent(in) :: permanent
        character(len=:), allocatable, intent(out) :: stage
        integer, intent(out) :: code

        call stage_beside(root, IMMUTABLE_BLOB, id, stage, code)
        if (code /= IMMUTABLE_OK) return
        call copy_checked(source, stage, id, READ_ONLY, permanent, code)
        if (code == IMMUTABLE_CORRUPT) code = IMMUTABLE_INVALID
    end subroutine object_stage_file

    subroutine copy_checked(source, path, id, mode, permanent, code)
        !! IMMUTABLE_CORRUPT without a file at `path` if the content is another.
        type(file_t), intent(in) :: source
        character(len=*), intent(in) :: path, id
        integer, intent(in) :: mode
        logical, intent(in) :: permanent
        integer, intent(out) :: code
        type(file_t) :: file
        type(status_t) :: status
        character(len=ID_LEN) :: digest

        code = IMMUTABLE_IO_ERROR
        call file_open(file, path, OPEN_WRITE, status, MUST_CREATE, PRIVATE_FILE)
        if (.not. status%ok()) return
        call read_and_hash(source, digest, status, copy=file)
        if (status%ok()) code = merge(IMMUTABLE_OK, IMMUTABLE_CORRUPT, digest == id)
        call finish(file, path, mode, permanent, code)
    end subroutine copy_checked

    subroutine finish(file, path, mode, permanent, code)
        !! Closes a new file, and removes it if `code` tells of a failure.
        type(file_t), intent(inout) :: file
        character(len=*), intent(in) :: path
        integer, intent(in) :: mode
        logical, intent(in) :: permanent
        integer, intent(inout) :: code
        type(status_t) :: status, closing

        if (code == IMMUTABLE_OK) call file_set_permissions(file, mode, status)
        if (code == IMMUTABLE_OK .and. status%ok() .and. permanent) call file_sync(file, status)
        call file_close(file, closing)
        if (code == IMMUTABLE_OK .and. .not. (status%ok() .and. closing%ok())) &
            code = IMMUTABLE_IO_ERROR
        if (code /= IMMUTABLE_OK) call file_remove(path, status)
    end subroutine finish

    subroutine object_publish(root, kind, id, stage, permanent, code)
        !! Gives the finished file `stage` its place. Whatever had this place is
        !! replaced: it was damaged, or it is the same.
        character(len=*), intent(in) :: root, id, stage
        integer, intent(in) :: kind
        logical, intent(in) :: permanent
        integer, intent(out) :: code
        type(status_t) :: status, other

        call name_rename(stage, object_path(root, kind, id), status)
        if (.not. status%ok()) then
            call file_remove(stage, other)
            ! Windows does not replace what another program reads just now
            call object_check(root, kind, id, code)
            if (code /= IMMUTABLE_OK) code = IMMUTABLE_IO_ERROR
            return
        end if
        if (permanent) then
            call folder_sync(object_folder(root, kind)//'/'//id(1:2), status)
            ! another program may just have created the folder
            if (status%ok()) call folder_sync(object_folder(root, kind), status)
        end if
        code = merge(IMMUTABLE_OK, IMMUTABLE_IO_ERROR, status%ok())
    end subroutine object_publish

    subroutine object_put_file(root, id, source, code)
        !! Stores the blob, also in the place of a damaged one.
        character(len=*), intent(in) :: root, id
        type(file_t), intent(in) :: source
        integer, intent(out) :: code
        character(len=:), allocatable :: stage

        call object_stage_file(root, id, source, store_durable(), stage, code)
        if (code == IMMUTABLE_OK) &
            call object_publish(root, IMMUTABLE_BLOB, id, stage, store_durable(), code)
    end subroutine object_put_file

    subroutine object_put_text(root, kind, id, text, code)
        !! `id` is the hash of `text`.
        character(len=*), intent(in) :: root, id, text
        integer, intent(in) :: kind
        integer, intent(out) :: code
        character(len=:), allocatable :: stage
        type(file_t) :: file
        type(status_t) :: status

        call stage_beside(root, kind, id, stage, code)
        if (code /= IMMUTABLE_OK) return
        call file_open(file, stage, OPEN_WRITE, status, MUST_CREATE, PRIVATE_FILE)
        if (status%ok()) then
            call file_write_at(file, 0_int64, text, len(text, int64), status)
            if (.not. status%ok()) code = IMMUTABLE_IO_ERROR
            call finish(file, stage, READ_ONLY, store_durable(), code)
        else
            code = IMMUTABLE_IO_ERROR
        end if
        if (code == IMMUTABLE_OK) &
            call object_publish(root, kind, id, stage, store_durable(), code)
    end subroutine object_put_text

    subroutine object_renew(root, kind, id, code)
        !! Marks a checked object as used now, so that cleaning up keeps it.
        !! Only its owner may set the time. In the store of several users an
        !! equal copy takes the place of the object of another user.
        character(len=*), intent(in) :: root, id
        integer, intent(in) :: kind
        integer, intent(out) :: code
        character(len=:), allocatable :: stage
        type(file_t) :: file
        type(status_t) :: status

        call file_set_modified(object_path(root, kind, id), time_now(), status)
        code = merge(IMMUTABLE_OK, IMMUTABLE_IO_ERROR, status%ok())
        if (status%code == STD_ERR_NOT_FOUND) code = IMMUTABLE_MISSING
        if (status%code /= STD_ERR_DENIED) return
        call object_open(root, kind, id, file, code)
        if (code /= IMMUTABLE_OK) return
        call stage_beside(root, kind, id, stage, code)
        if (code == IMMUTABLE_OK) &
            call copy_checked(file, stage, id, READ_ONLY, store_durable(), code)
        call file_close(file, status)
        if (code == IMMUTABLE_OK) &
            call object_publish(root, kind, id, stage, store_durable(), code)
    end subroutine object_renew

    ! taking out

    subroutine restore_begin(path, folder, stage, status)
        !! What shall appear as `path` is first written as `stage` in the same
        !! folder, which is created if it is missing.
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: folder, stage
        type(status_t), intent(out) :: status
        integer :: slash

        slash = index(path, '/', back=.true.)
        folder = '.'
        if (slash > 0) folder = path(:max(1, slash - 1))
        call store_folder(folder, status)
        if (status%ok()) call new_stage(folder, stage, status)
    end subroutine restore_begin

    subroutine restore_end(stage, path, folder, permanent, status)
        !! Nothing that is there is replaced. `stage` is gone if this fails.
        character(len=*), intent(in) :: stage, path, folder
        logical, intent(in) :: permanent
        type(status_t), intent(out) :: status
        type(status_t) :: removed

        call name_rename(stage, path, status, replace=.false.)
        if (.not. status%ok()) then
            call folder_remove_tree(stage, removed)
        else if (permanent) then
            call folder_sync(folder, status)
        end if
    end subroutine restore_end

    subroutine object_restore(root, id, path, mode, share, must_share, permanent, shared, code)
        !! Writes the blob to the new file `path`. With `share` it uses the same
        !! blocks of the disk as the object if the file system can do that, and
        !! with `must_share` that is an error if not. `shared` tells whether.
        character(len=*), intent(in) :: root, id, path
        integer, intent(in) :: mode
        logical, intent(in) :: share, must_share, permanent
        logical, intent(out) :: shared
        integer, intent(out) :: code
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=ID_LEN) :: digest

        shared = .false.
        if (.not. share) then
            call object_open(root, IMMUTABLE_BLOB, id, file, code)
            if (code /= IMMUTABLE_OK) return
            call copy_checked(file, path, id, mode, permanent, code)
            call file_close(file, status)
            return
        end if
        code = IMMUTABLE_IO_ERROR
        call file_info(path, info, status, follow=.false.)
        if (status%code /= STD_ERR_NOT_FOUND) return
        call file_copy(object_path(root, IMMUTABLE_BLOB, id), path, status, &
            permissions=PRIVATE_FILE, share=.true., shared=shared)
        if (status%code == STD_ERR_NOT_FOUND) code = IMMUTABLE_MISSING
        if (.not. status%ok()) return
        call file_open(file, path, OPEN_READ_WRITE, status)
        if (.not. status%ok()) then
            shared = .false.
            call file_remove(path, status)
            return
        end if
        if (must_share .and. .not. shared) then
            code = IMMUTABLE_UNSUPPORTED
        else
            call file_hash(file, digest, code)
            if (code == IMMUTABLE_OK .and. digest /= id) code = IMMUTABLE_CORRUPT
        end if
        call finish(file, path, mode, permanent, code)
        shared = shared .and. code == IMMUTABLE_OK
    end subroutine object_restore

end module fortsched_store_objects
