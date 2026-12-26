module fx_action_files
    !! The files of action records in <root>/actions/sha256/<ab>/<key>, their
    !! locks, and the place where the regular sweep over them continues.
    !! Records are replaced in one step, so reading them needs no lock.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, &
        file_unlock, file_info, file_read_at, file_read_all, file_remove, &
        file_set_modified, file_write_all, folder_list, folder_sync, time_now, &
        KIND_FILE, OPEN_READ, OPEN_READ_WRITE, CREATE_IF_MISSING
    use fx_immutable_manifest, only: immutable_id_valid
    use fx_store_files, only: store_durable, store_folder
    implicit none
    private

    integer, parameter, public :: RECORD_OK = 0, RECORD_MISSING = 1, RECORD_BUSY = 2, &
        RECORD_YOUNG = 3, RECORD_ERROR = 4

    integer, parameter :: KEY_LEN = 64
    integer, parameter :: LONGEST_RECORD = 512
    integer, parameter :: SHARDS = 256
    integer(int64), parameter :: SECOND = 1000000000_int64

    !! A pass visits the shards one after another over many calls. `offset`
    !! counts the entries of the current shard that are done. Entries that come
    !! or go meanwhile may be skipped until the next pass.
    type, public :: sweep_t
        integer :: shard = 0
        integer(int64) :: offset = 0, last_scan = 0, last_gc = 0
        type(string_list_t), private :: names
        integer, private :: listed = -1
    end type sweep_t

    public :: record_lock, record_unlock, record_read, record_write, record_age, &
        record_remove, record_set_touch_interval
    public :: sweep_begin, sweep_load, sweep_save, sweep_next

    integer(int64), save :: touch_interval = 300

contains

    subroutine record_lock(root, key, lock, code, wait)
        !! RECORD_BUSY only without `wait`.
        character(len=*), intent(in) :: root, key
        type(file_t), intent(out) :: lock
        integer, intent(out) :: code
        logical, intent(in) :: wait
        type(status_t) :: status

        code = RECORD_ERROR
        if (.not. immutable_id_valid(key)) return
        call store_folder(shard_folder(root, key(1:2)), status)
        if (.not. status%ok()) return
        call lock_file(record_path(root, key)//'.lock', lock, code, wait)
    end subroutine record_lock

    subroutine lock_file(path, lock, code, wait)
        character(len=*), intent(in) :: path
        type(file_t), intent(out) :: lock
        integer, intent(out) :: code
        logical, intent(in) :: wait
        type(status_t) :: status, closing

        code = RECORD_ERROR
        call file_open(lock, path, OPEN_READ_WRITE, status, CREATE_IF_MISSING, &
            int(o'600'), follow=.false.)
        if (.not. status%ok()) return
        call file_lock(lock, status, wait=wait)
        code = RECORD_OK
        if (status%ok()) return
        code = RECORD_ERROR
        if (status%code == STD_ERR_BUSY) code = RECORD_BUSY
        call file_close(lock, closing)
    end subroutine lock_file

    subroutine record_unlock(lock, code)
        type(file_t), intent(inout) :: lock
        integer, intent(out) :: code
        type(status_t) :: status, closing

        ! a program started meanwhile may hold a copy of the open file
        call file_unlock(lock, status)
        call file_close(lock, closing)
        code = merge(RECORD_OK, RECORD_ERROR, status%ok() .and. closing%ok())
    end subroutine record_unlock

    subroutine record_set_touch_interval(seconds)
        !! Reads renew the time of last use when it is older than this.
        integer(int64), intent(in) :: seconds
        touch_interval = max(1_int64, seconds)
    end subroutine record_set_touch_interval

    subroutine record_read(root, key, text, code, used)
        !! With `used` the record counts as used now. Its time of modification
        !! orders the records by last use, and what was used recently stays.
        character(len=*), intent(in) :: root, key
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: code
        logical, intent(in) :: used
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: attempt

        text = ''
        code = RECORD_ERROR
        if (.not. immutable_id_valid(key)) return
        ! On NFS a record that is just replaced can fail with an error. A missing
        ! one is not tried again.
        do attempt = 1, 4
            call read_once(record_path(root, key), text, info, code)
            if (code /= RECORD_ERROR) exit
        end do
        if (code /= RECORD_OK .or. .not. used) return
        if (age_of(info) < touch_interval) return
        ! Not essential: a lost time only makes the record look older.
        call file_set_modified(record_path(root, key), time_now(), status)
    end subroutine record_read

    subroutine read_once(path, text, info, code)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        type(file_info_t), intent(out) :: info
        integer, intent(out) :: code
        type(file_t) :: file
        type(status_t) :: status, closing
        integer(int64) :: got

        text = ''
        call file_open(file, path, OPEN_READ, status, follow=.false.)
        code = code_of(status)
        if (code /= RECORD_OK) return
        code = RECORD_ERROR
        call file_info(file, info, status)
        if (status%ok() .and. info%kind == KIND_FILE .and. &
            info%size <= LONGEST_RECORD) then
            deallocate (text)
            allocate (character(len=info%size) :: text)
            call file_read_at(file, 0_int64, text, info%size, got, status)
            if (status%ok() .and. got == info%size) code = RECORD_OK
        end if
        call file_close(file, closing)
    end subroutine read_once

    subroutine record_write(root, key, text, code)
        character(len=*), intent(in) :: root, key, text
        integer, intent(out) :: code
        type(status_t) :: status

        code = RECORD_ERROR
        if (len(text) == 0 .or. .not. immutable_id_valid(key)) return
        call store_folder(shard_folder(root, key(1:2)), status)
        if (status%ok()) call file_write_all(record_path(root, key), text, status, &
            permissions=int(o'600'), permanent=store_durable())
        code = code_of(status)
    end subroutine record_write

    subroutine record_age(root, key, min_age, code)
        !! RECORD_OK if nobody used the record for `min_age` seconds.
        character(len=*), intent(in) :: root, key
        integer(int64), intent(in) :: min_age
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status

        code = RECORD_ERROR
        if (min_age < 0 .or. .not. immutable_id_valid(key)) return
        call file_info(record_path(root, key), info, status, follow=.false.)
        code = code_of(status)
        if (code /= RECORD_OK) return
        if (info%kind /= KIND_FILE) then
            code = RECORD_ERROR
        else if (age_of(info) < min_age) then
            code = RECORD_YOUNG
        end if
    end subroutine record_age

    subroutine record_remove(root, key, code)
        !! A record that is gone already is no error.
        character(len=*), intent(in) :: root, key
        integer, intent(out) :: code
        type(status_t) :: status

        code = RECORD_ERROR
        if (.not. immutable_id_valid(key)) return
        call file_remove(record_path(root, key), status)
        if (status%code == STD_ERR_NOT_FOUND) status = status_t()
        if (status%ok() .and. store_durable()) &
            call folder_sync(shard_folder(root, key(1:2)), status)
        code = code_of(status)
    end subroutine record_remove

    ! the regular sweep

    subroutine sweep_begin(root, lock, code)
        !! Only one process at a time sweeps. The others do not wait for it.
        character(len=*), intent(in) :: root
        type(file_t), intent(out) :: lock
        integer, intent(out) :: code
        call lock_file(root//'/.fx-metadata/action-maintenance.lock', lock, code, &
            wait=.false.)
    end subroutine sweep_begin

    subroutine sweep_load(root, sweep, code)
        !! The first sweep of a store starts at the beginning.
        character(len=*), intent(in) :: root
        type(sweep_t), intent(out) :: sweep
        integer, intent(out) :: code
        character(len=:), allocatable :: text
        type(file_info_t) :: info
        integer :: ios

        call read_once(cursor_path(root), text, info, code)
        if (code == RECORD_MISSING) code = RECORD_OK
        if (code /= RECORD_OK .or. len(text) == 0) return
        code = RECORD_ERROR
        if (index(text, 'FXMAINT1 ') /= 1) return
        read (text(10:), *, iostat=ios) sweep%shard, sweep%offset, sweep%last_scan, &
            sweep%last_gc
        if (ios /= 0) return
        if (cursor_text(sweep) == text .and. cursor_valid(sweep)) code = RECORD_OK
    end subroutine sweep_load

    subroutine sweep_save(root, sweep, code)
        character(len=*), intent(in) :: root
        type(sweep_t), intent(in) :: sweep
        integer, intent(out) :: code
        type(status_t) :: status

        code = RECORD_ERROR
        if (.not. cursor_valid(sweep)) return
        call file_write_all(cursor_path(root), cursor_text(sweep), status, &
            permissions=int(o'600'), permanent=store_durable())
        code = code_of(status)
    end subroutine sweep_save

    subroutine sweep_next(root, sweep, budget, key, code)
        !! The next record, or an empty `key` at the end of a pass and of the
        !! budget. Each entry and each shard takes 1 from the budget.
        character(len=*), intent(in) :: root
        type(sweep_t), intent(inout) :: sweep
        integer, intent(inout) :: budget
        character(len=KEY_LEN), intent(out) :: key
        integer, intent(out) :: code
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        character(len=2) :: shard

        key = ''
        code = RECORD_OK
        do while (budget > 0)
            write (shard, '(z2.2)') sweep%shard
            shard = to_lower(shard)
            if (sweep%listed /= sweep%shard) then
                call folder_list(shard_folder(root, shard), sweep%names, kinds, status)
                if (code_of(status) == RECORD_ERROR) then
                    code = RECORD_ERROR
                    return
                end if
                sweep%listed = sweep%shard
            end if
            budget = budget - 1
            if (sweep%offset < sweep%names%n) then
                sweep%offset = sweep%offset + 1
                associate (name => sweep%names%items(sweep%offset)%s)
                    if (len(name) /= KEY_LEN) cycle
                    if (name(1:2) /= shard .or. .not. immutable_id_valid(name)) cycle
                    key = name
                    return
                end associate
            end if
            sweep%offset = 0
            sweep%shard = modulo(sweep%shard + 1, SHARDS)
            sweep%listed = -1
            if (sweep%shard == 0) return
        end do
    end subroutine sweep_next

    pure logical function cursor_valid(sweep)
        type(sweep_t), intent(in) :: sweep
        cursor_valid = sweep%shard >= 0 .and. sweep%shard < SHARDS .and. &
            min(sweep%offset, sweep%last_scan, sweep%last_gc) >= 0
    end function cursor_valid

    function cursor_text(sweep) result(text)
        type(sweep_t), intent(in) :: sweep
        character(len=:), allocatable :: text
        character(len=100) :: line
        write (line, '(a,3(1x,i0),1x,i0)') 'FXMAINT1', sweep%shard, sweep%offset, &
            sweep%last_scan, sweep%last_gc
        text = trim(line)//achar(10)
    end function cursor_text

    ! names and codes

    pure function shard_folder(root, shard) result(path)
        character(len=*), intent(in) :: root, shard
        character(len=len(root) + 18) :: path
        path = root//'/actions/sha256/'//shard
    end function shard_folder

    pure function record_path(root, key) result(path)
        character(len=*), intent(in) :: root, key
        character(len=len(root) + 19 + len(key)) :: path
        path = shard_folder(root, key(1:2))//'/'//key
    end function record_path

    pure function cursor_path(root) result(path)
        character(len=*), intent(in) :: root
        character(len=len(root) + 39) :: path
        path = root//'/.fx-metadata/action-maintenance.cursor'
    end function cursor_path

    pure integer function code_of(status) result(code)
        type(status_t), intent(in) :: status
        code = RECORD_ERROR
        if (status%code == STD_ERR_NOT_FOUND) code = RECORD_MISSING
        if (status%ok()) code = RECORD_OK
    end function code_of

    integer(int64) function age_of(info) result(seconds)
        !! Whole seconds. Negative if another computer's clock is ahead.
        type(file_info_t), intent(in) :: info
        seconds = time_now()/SECOND - info%modified/SECOND
    end function age_of

end module fx_action_files
