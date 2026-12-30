module fortsched_action_files
    !! The files of action records in <root>/actions/sha256/<ab>/<key>, and
    !! their locks.
    !! Records are replaced in one step, so reading them needs no lock.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_info, &
        file_read_at, file_remove, file_set_modified, file_write_all, folder_sync, &
        time_now, KIND_FILE, OPEN_READ
    use fortsched_immutable_manifest, only: immutable_id_valid
    use fortsched_store_files, only: store_durable, store_folder, store_lock, store_unlock
    implicit none
    private

    integer, parameter, public :: RECORD_OK = 0, RECORD_MISSING = 1, RECORD_BUSY = 2, &
        RECORD_YOUNG = 3, RECORD_ERROR = 4

    integer, parameter :: LONGEST_RECORD = 512
    integer(int64), parameter :: SECOND = 1000000000_int64

    public :: record_lock, record_unlock, record_read, record_write, record_age, &
        record_remove, record_set_touch_interval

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
        call store_lock(record_path(root, key)//'.lock', lock, status, wait)
        code = code_of(status)
        if (status%code == STD_ERR_BUSY) code = RECORD_BUSY
    end subroutine record_lock

    subroutine record_unlock(lock, code)
        type(file_t), intent(inout) :: lock
        integer, intent(out) :: code
        type(status_t) :: status

        call store_unlock(lock, status)
        code = code_of(status)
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

end module fortsched_action_files
