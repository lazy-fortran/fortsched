module fx_store_files
    !! What all files of the store share: whether they survive a power failure,
    !! and folders that appear together with the ones above them.
    use, intrinsic :: iso_c_binding, only: c_int
    use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_EXISTS, STD_ERR_NOT_FOUND
    use fortstd_system, only: folder_create, folder_exists, folder_sync
    implicit none
    private
    public :: store_durable, store_set_durable, store_folder

    interface
        integer(c_int) function c_store_durable() bind(C, name='fx_store_durable')
            import :: c_int
        end function c_store_durable
        subroutine c_store_set_durable(on) bind(C, name='fx_store_set_durable')
            import :: c_int
            integer(c_int), value :: on
        end subroutine c_store_set_durable
    end interface

contains

    logical function store_durable()
        store_durable = c_store_durable() /= 0_c_int
    end function store_durable

    subroutine store_set_durable(on)
        !! Without it a power failure may damage entries, which a cache of
        !! results that can be computed again accepts for its speed.
        logical, intent(in) :: on
        call c_store_set_durable(merge(1_c_int, 0_c_int, on))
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

end module fx_store_files
