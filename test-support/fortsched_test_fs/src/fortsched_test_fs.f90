module fortsched_test_fs
    !! File operations of the tests, with 0 for success. They change only what
    !! lies below a temporary folder.
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: starts_with
    use fortstd_system, only: file_t, file_close, file_lock, file_open, file_set_permissions, file_unlock, &
        folder_create, folder_exists, folder_remove_tree, name_rename, name_resolve, &
        system_set_variable, CREATE_IF_MISSING, OPEN_READ_WRITE
    implicit none
    private
    public :: fortsched_test_mkdir_p, fortsched_test_remove_tree, fortsched_test_rename
    public :: fortsched_test_chmod
    public :: fortsched_test_lock, fortsched_test_unlock
    public :: fortsched_test_set_variable, fortsched_test_temp_root

contains

    pure integer function result_of(status) result(ierr)
        type(status_t), intent(in) :: status
        ierr = merge(0, -1, status%ok())
    end function result_of

    subroutine temporary_folder(path, status)
        !! TMPDIR or /var/tmp, without symbolic links.
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status
        character(len=4096) :: selected
        integer :: missing

        call get_environment_variable('TMPDIR', selected, status=missing)
        if (missing /= 0 .or. len_trim(selected) == 0) selected = '/var/tmp'
        call name_resolve(trim(selected), path, status)
    end subroutine temporary_folder

    logical function is_fixture(path)
        character(len=*), intent(in) :: path
        character(len=4096) :: selected
        character(len=:), allocatable :: temporary, physical
        type(status_t) :: status
        integer :: missing

        is_fixture = .false.
        if (index(path//'/', '/../') > 0 .or. index(path//'/', '/./') > 0 .or. &
            index(path(2:), '//') > 0) return
        is_fixture = is_below(path, '/tmp') .or. is_below(path, '/var/tmp')
        call name_resolve('/tmp', physical, status)
        if (status%ok()) is_fixture = is_fixture .or. is_below(path, physical)
        call name_resolve('/var/tmp', physical, status)
        if (status%ok()) is_fixture = is_fixture .or. is_below(path, physical)
        call get_environment_variable('TMPDIR', selected, status=missing)
        if (missing == 0) is_fixture = is_fixture .or. is_below(path, trim(selected))
        call temporary_folder(temporary, status)
        if (status%ok()) is_fixture = is_fixture .or. is_below(path, temporary)
    end function is_fixture

    pure logical function is_below(path, folder)
        character(len=*), intent(in) :: path, folder
        is_below = len(folder) > 1 .and. starts_with(path, folder//'/') .and. &
            len(path) > len(folder) + 1
    end function is_below

    integer function fortsched_test_temp_root(out, cap) result(ierr)
        !! Ends with a null character.
        character(kind=c_char), intent(out) :: out(*)
        integer, intent(in) :: cap
        character(len=:), allocatable :: path
        type(status_t) :: status
        integer :: k

        call temporary_folder(path, status)
        ierr = -1
        if (.not. status%ok() .or. len(path) >= cap) return
        do k = 1, len(path)
            out(k) = path(k:k)
        end do
        out(len(path) + 1) = c_null_char
        ierr = 0
    end function fortsched_test_temp_root

    integer function fortsched_test_lock(path, lock) result(ierr)
        character(len=*), intent(in) :: path
        type(file_t), intent(out) :: lock
        type(status_t) :: status

        call file_open(lock, trim(path), OPEN_READ_WRITE, status, CREATE_IF_MISSING, &
            int(o'600'), follow=.false.)
        if (status%ok()) call file_lock(lock, status)
        ierr = result_of(status)
    end function fortsched_test_lock

    integer function fortsched_test_unlock(lock) result(ierr)
        type(file_t), intent(inout) :: lock
        type(status_t) :: status, closing

        ! a child process may hold a copy of the open file
        call file_unlock(lock, status)
        call file_close(lock, closing)
        ierr = merge(0, -1, status%ok() .and. closing%ok())
    end function fortsched_test_unlock

    integer function fortsched_test_mkdir_p(path) result(ierr)
        character(len=*), intent(in) :: path
        type(status_t) :: status

        call folder_create(trim(path), status, parents=.true.)
        ierr = result_of(status)
        if (.not. folder_exists(trim(path))) ierr = -1
    end function fortsched_test_mkdir_p

    integer function fortsched_test_remove_tree(path) result(ierr)
        !! What is not there is no error.
        character(len=*), intent(in) :: path
        type(status_t) :: status

        ierr = -1
        if (.not. is_fixture(trim(path))) return
        call folder_remove_tree(trim(path), status)
        if (status%code == STD_ERR_NOT_FOUND) status = status_t()
        ierr = result_of(status)
    end function fortsched_test_remove_tree

    integer function fortsched_test_rename(source, destination) result(ierr)
        character(len=*), intent(in) :: source, destination
        type(status_t) :: status

        ierr = -1
        if (.not. (is_fixture(trim(source)) .and. is_fixture(trim(destination)))) return
        call name_rename(trim(source), trim(destination), status)
        ierr = result_of(status)
    end function fortsched_test_rename

    integer function fortsched_test_chmod(path, mode) result(ierr)
        character(len=*), intent(in) :: path
        integer, intent(in) :: mode
        type(status_t) :: status

        ierr = -1
        if (.not. is_fixture(trim(path))) return
        call file_set_permissions(trim(path), mode, status)
        ierr = result_of(status)
    end function fortsched_test_chmod

    integer function fortsched_test_set_variable(name, value) result(ierr)
        character(len=*), intent(in) :: name, value
        type(status_t) :: status

        call system_set_variable(trim(name), trim(value), status)
        ierr = result_of(status)
    end function fortsched_test_set_variable
end module fortsched_test_fs
