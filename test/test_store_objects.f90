! What the store refuses, and that it leaves nothing unfinished behind.
program test_store_objects
    use, intrinsic :: iso_c_binding, only: c_char, c_long, c_null_char
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, starts_with
    use fortstd_system, only: file_remove, file_write_all, folder_create, folder_exists, &
        folder_list, folder_remove_tree, link_create
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_suite_summary, test_suite_exit
    use fortsched_immutable_batch, only: immutable_batch_t, immutable_batch_begin, &
        immutable_batch_end, immutable_batch_put_file
    use fortsched_immutable_manifest, only: immutable_manifest_serialize
    use fortsched_immutable_store, only: immutable_store_t, immutable_store_blob_path, &
        immutable_store_init, immutable_store_materialize_blob, immutable_store_put_blob, &
        immutable_store_tree_path, immutable_store_verify_blob, immutable_tree_entry_t, &
        IMMUTABLE_BLOB, IMMUTABLE_CORRUPT, IMMUTABLE_INVALID, IMMUTABLE_MATERIALIZE_CLONE, &
        IMMUTABLE_MATERIALIZE_COPY, IMMUTABLE_MISSING, IMMUTABLE_OK, IMMUTABLE_UNSUPPORTED
    use fortsched_immutable_tree, only: immutable_store_materialize_tree, immutable_store_put_tree, &
        immutable_store_verify_tree
    use fortsched_proc, only: proc_pid
    use fortsched_test_fs, only: fortsched_test_temp_root
    use fortsched_test_process, only: test_fsync_calls
    implicit none

    integer, parameter :: READ_ONLY = int(o'444')
    type(test_suite_t) :: suite
    type(immutable_store_t) :: store
    type(status_t) :: status
    character(len=:), allocatable :: root, source
    character(len=64) :: id
    character(len=512, kind=c_char) :: scratch
    character(len=16) :: number
    integer :: code

    call test_suite_init(suite, 'store_objects')
    scratch = c_null_char
    if (fortsched_test_temp_root(scratch, len(scratch)) /= 0) stop 20
    write (number, '(i0)') proc_pid()
    root = scratch(:index(scratch, c_null_char) - 1)//'/fx-objects-'//trim(number)
    source = root//'/source'
    id = sha256_string('content')
    call immutable_store_init(store, root//'/store', code)
    call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'store initializes')
    call write_text(source, 'content')

    call everything_is_made_permanent()
    call wrong_content_leaves_nothing()
    call batch_without_commit_leaves_nothing()
    call tree_needs_its_files()
    call other_list_under_the_name()
    call link_in_place_of_a_blob()
    call existing_folder_stays()
    call no_silent_copy()

    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine write_text(path, text)
        character(len=*), intent(in) :: path, text

        call file_write_all(path, text, status)
        call test_assert(suite, status%ok(), 'fixture is written')
    end subroutine write_text

    !! Unfinished files beside the place of the blob `name`.
    integer function unfinished(name)
        character(len=*), intent(in) :: name
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        character(len=:), allocatable :: path
        integer :: i

        path = trim(immutable_store_blob_path(store, name))
        call folder_list(path(:index(path, '/', back=.true.) - 1), names, kinds, status)
        call test_assert(suite, status%ok(), 'the folder of the blob is there')
        unfinished = 0
        do i = 1, names%n
            if (starts_with(names%items(i)%s, '.fx-owned-')) unfinished = unfinished + 1
        end do
    end function unfinished

    function one_entry(name) result(entries)
        character(len=*), intent(in) :: name
        type(immutable_tree_entry_t) :: entries(1)

        entries(1)%path = 'file'
        entries(1)%role = 'input'
        entries(1)%object_id = name
        entries(1)%mode = int(o'644')
        entries(1)%kind = IMMUTABLE_BLOB
    end function one_entry

    subroutine everything_is_made_permanent()
        character(len=64) :: stored
        integer(c_long) :: before

        call write_text(root//'/permanent', 'permanent')
        before = test_fsync_calls()
        call immutable_store_put_blob(store, root//'/permanent', stored, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'first blob is stored')
        call test_assert_equal_int(suite, 3, int(test_fsync_calls() - before), &
            'content, its name and the name of its folder are made permanent')
    end subroutine everything_is_made_permanent

    subroutine wrong_content_leaves_nothing()
        type(immutable_batch_t) :: batch
        character(len=64) :: other

        other = sha256_string('other content')
        call immutable_batch_begin(store, batch, code)
        call immutable_batch_put_file(store, batch, source, other, code)
        call test_assert_equal_int(suite, IMMUTABLE_INVALID, code, 'wrong content is refused')
        call test_assert_equal_int(suite, 0, unfinished(other), 'and its copy is removed')
        call immutable_batch_end(batch)
    end subroutine wrong_content_leaves_nothing

    subroutine batch_without_commit_leaves_nothing()
        type(immutable_batch_t) :: batch

        call immutable_batch_begin(store, batch, code)
        call immutable_batch_put_file(store, batch, source, id, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'batch takes the file')
        call test_assert_equal_int(suite, 1, unfinished(id), 'the copy waits beside its place')
        call immutable_batch_end(batch)
        call test_assert_equal_int(suite, 0, unfinished(id), 'its end removes the copy')
    end subroutine batch_without_commit_leaves_nothing

    subroutine tree_needs_its_files()
        character(len=64) :: tree

        call immutable_store_put_tree(store, one_entry(id), tree, code)
        call test_assert_equal_int(suite, IMMUTABLE_MISSING, code, 'no tree without its file')
    end subroutine tree_needs_its_files

    !! A list that is valid but not the one the name stands for.
    subroutine other_list_under_the_name()
        character(len=64) :: tree, stored
        character(len=:), allocatable :: path, other

        call immutable_store_put_blob(store, source, stored, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'blob is stored')
        call immutable_store_put_tree(store, one_entry(id), tree, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'tree is stored')
        block
            type(immutable_tree_entry_t) :: entries(1)

            entries = one_entry(id)
            entries(1)%path = 'elsewhere'
            other = immutable_manifest_serialize(entries)
        end block
        path = trim(immutable_store_tree_path(store, tree))
        call file_remove(path, status)
        call file_write_all(path, other, status, permissions=READ_ONLY)
        call test_assert(suite, status%ok(), 'tree is exchanged')
        call immutable_store_verify_tree(store, tree, code)
        call test_assert_equal_int(suite, IMMUTABLE_CORRUPT, code, 'the exchange is found')
        call immutable_store_put_tree(store, one_entry(id), tree, code)
        call immutable_store_verify_tree(store, tree, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'storing again repairs it')
    end subroutine other_list_under_the_name

    !! Even one to the right content: the target may change at any time.
    subroutine link_in_place_of_a_blob()
        character(len=:), allocatable :: path, outside
        character(len=64) :: stored

        path = trim(immutable_store_blob_path(store, id))
        outside = root//'/outside'
        call file_write_all(outside, 'content', status, permissions=READ_ONLY)
        call file_remove(path, status)
        call link_create(outside, path, status)
        if (status%ok()) then
            call immutable_store_verify_blob(store, id, code)
            call test_assert_equal_int(suite, IMMUTABLE_CORRUPT, code, 'a link is no blob')
        end if
        call immutable_store_put_blob(store, source, stored, code)
        call immutable_store_verify_blob(store, id, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'storing again repairs it')
    end subroutine link_in_place_of_a_blob

    subroutine existing_folder_stays()
        character(len=64) :: tree
        character(len=:), allocatable :: folder
        logical :: cloned
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)

        folder = root//'/existing'
        call folder_create(folder, status)
        call immutable_store_put_tree(store, one_entry(id), tree, code)
        call immutable_store_materialize_tree(store, tree, folder, IMMUTABLE_MATERIALIZE_COPY, &
            cloned, code)
        call test_assert(suite, code /= IMMUTABLE_OK, 'no tree in place of an empty folder')
        call folder_list(folder, names, kinds, status)
        call test_assert(suite, folder_exists(folder) .and. names%n == 0, 'which stays empty')
    end subroutine existing_folder_stays

    !! /dev/shm of Linux cannot share blocks between files.
    subroutine no_silent_copy()
        type(immutable_store_t) :: memory
        character(len=:), allocatable :: folder
        character(len=64) :: stored
        logical :: cloned, exists

        if (.not. folder_exists('/dev/shm')) return
        folder = '/dev/shm/fx-objects-'//trim(number)
        call immutable_store_init(memory, folder//'/store', code)
        call immutable_store_put_blob(memory, source, stored, code)
        call test_assert_equal_int(suite, IMMUTABLE_OK, code, 'blob is stored in memory')
        call immutable_store_materialize_blob(memory, id, folder//'/copy', READ_ONLY, &
            IMMUTABLE_MATERIALIZE_CLONE, cloned, code)
        call test_assert_equal_int(suite, IMMUTABLE_UNSUPPORTED, code, &
            'a copy where sharing is wanted is an error')
        inquire (file=folder//'/copy', exist=exists)
        call test_assert(suite, .not. exists .and. .not. cloned, 'and leaves no file')
        call folder_remove_tree(folder, status)
    end subroutine no_silent_copy

end program test_store_objects
