module fortsched_store_files
    !! What all files of the store share: whether they survive a power failure,
    !! and folders that appear together with the ones above them.
    use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_EXISTS, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_close, file_lock, file_open, file_unlock, &
        folder_create, folder_exists, folder_sync, CREATE_IF_MISSING, OPEN_READ_WRITE
    implicit none
    private
    public :: store_durable, store_set_durable, store_folder, store_lock, store_unlock

    logical, save :: durable = .true.

contains

    logical function store_durable()
        store_durable = durable
    end function store_durable

    subroutine store_set_durable(on)
        !! Without it a power failure may damage entries, which a cache of
        !! results that can be computed again accepts for its speed.
        logical, intent(in) :: on
        durable = on
    end subroutine store_set_durable

    recursive subroutine store_folder(path, status)
        !! Creates the folder and those above it. One that is there is no error.
        character(len=*), intent(in) :: path
        type(status_t), intent(out) :: status
        integer :: slash

        if (folder_exists(path)) return
        call folder_create(path, status)
        slash = index(path, '/', back=.true.)
        if (status%code == STD_ERR_NOT_FOUND .and. slash > 1) then
            call store_folder(path(:slash - 1), status)
            if (.not. status%ok()) return
            call folder_create(path, status)
        end if
        if (status%code == STD_ERR_EXISTS) then
            ! another process was faster, or a file has this name
            if (folder_exists(path)) status = status_t()
            return
        end if
        if (status%ok() .and. slash > 0 .and. store_durable()) then
            call folder_sync(path(:max(1, slash - 1)), status)
            ! a folder that may be passed through but not read cannot be synced
            if (status%code == STD_ERR_DENIED) status = status_t()
        end if
    end subroutine store_folder

    subroutine store_lock(path, lock, status, wait)
        !! STD_ERR_BUSY only without `wait`.
        character(len=*), intent(in) :: path
        type(file_t), intent(out) :: lock
        type(status_t), intent(out) :: status
        logical, intent(in) :: wait
        type(status_t) :: closing

        call file_open(lock, path, OPEN_READ_WRITE, status, CREATE_IF_MISSING, &
            int(o'600'), follow=.false.)
        if (.not. status%ok()) return
        call file_lock(lock, status, wait=wait)
        if (.not. status%ok()) call file_close(lock, closing)
    end subroutine store_lock

    subroutine store_unlock(lock, status)
        type(file_t), intent(inout) :: lock
        type(status_t), intent(out) :: status
        type(status_t) :: closing

        ! a program started meanwhile may hold a copy of the open file
        call file_unlock(lock, status)
        call file_close(lock, closing)
        if (status%ok()) status = closing
    end subroutine store_unlock

end module fortsched_store_files
