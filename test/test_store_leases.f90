program test_store_leases
    !! What each change of the leases leaves in their file.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_info, file_info_t, file_read_all, file_write_all, &
        folder_create, folder_create_temporary, folder_remove_tree
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert_equal_int, &
        test_assert_equal_str, test_suite_summary, test_suite_exit
    use fortsched_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID, &
        IMMUTABLE_MISSING
    use fortsched_store_leases, only: lease_end, lease_roots, lease_roots_end, lease_take, &
        lease_take_graph
    implicit none
    character(len=*), parameter :: NL = achar(10)
    character(len=64), parameter :: A = repeat('a', 64), B = repeat('b', 64), C = repeat('c', 64)
    character(len=*), parameter :: OTHERS = &
        'R||me|t1|other|blob|'//A//NL//'R||me|t2|store|blob|'//A//NL// &
        'R||you|t1|store|blob|'//A//NL//'P|P1|me|t1|store|blob|'//A//NL// &
        'P|P2|me|t1|store|blob|'//B//NL//'L|L3|me|t1|store|tree|'//C//NL
    type(test_suite_t) :: suite
    type(status_t) :: status
    type(file_info_t) :: info
    character(len=:), allocatable :: root, token
    integer :: code
    integer(int64) :: epoch

    call test_suite_init(suite, 'store_leases')
    call folder_create_temporary('fx-leases', root, status)
    call folder_create(root//'/blobs/sha256', status, parents=.true.)
    call folder_create(root//'/trees/sha256', status, parents=.true.)
    call folder_create(root//'/.fx-metadata', status)

    ! roots
    call begin(OTHERS//'R||me|t1|store|blob|'//A//NL)
    call lease_roots_end(root, 'me', 't1', 'store', code, epoch)
    call expect(IMMUTABLE_OK, 8, OTHERS, 'only roots of this owner, start and reason end')

    call begin(OTHERS//'R||me|t1|store|blob|'//A//NL)
    call lease_roots(root, 'me', 't1', 'store', ['blob'], [B], code, epoch)
    call expect(IMMUTABLE_OK, 8, OTHERS//'R||me|t1|store|blob|'//B//NL, 'another root')

    call begin('')
    call lease_roots(root, 'me', 't1', 'store', ['blob', 'blob', 'tree'], [A, A, A], code, epoch)
    call expect(IMMUTABLE_OK, 8, 'R||me|t1|store|blob|'//A//NL//'R||me|t1|store|tree|'//A//NL, &
        'an object named twice is written once')
    call lease_roots(root, 'me', 't1', 'store', ['tree', 'blob'], [A, A], code, epoch)
    call expect(IMMUTABLE_OK, 8, 'R||me|t1|store|blob|'//A//NL//'R||me|t1|store|tree|'//A//NL, &
        'the same roots change nothing')

    ! what is being stored becomes a root
    call begin(OTHERS)
    call lease_roots(root, 'me', 't1', 'store', ['blob'], [C], code, epoch, 'P2')
    call expect(IMMUTABLE_OK, 8, without(OTHERS, 5)//'R||me|t1|store|blob|'//C//NL, &
        'storing ends with its own token only')
    call begin(OTHERS)
    call lease_roots(root, 'me', 't1', 'store', ['blob'], [C], code, epoch, 'P9')
    call expect(IMMUTABLE_IO_ERROR, 7, OTHERS, 'an unknown token changes nothing')
    call lease_roots(root, 'me', 't1', 'store', ['blob'], [C], code, epoch, 'L3')
    call expect(IMMUTABLE_IO_ERROR, 7, OTHERS, 'a token for reading is none for storing')

    ! ends
    call begin(OTHERS)
    call lease_end(root, 'me', 't1', 'P1', code, epoch)
    call expect(IMMUTABLE_OK, 8, without(OTHERS, 4), 'one token ends')
    call begin(OTHERS)
    call lease_end(root, 'you', 't1', 'P1', code, epoch)
    call expect(IMMUTABLE_MISSING, 7, OTHERS, 'the token of another owner stays')
    call lease_end(root, 'me', 't2', 'P1', code, epoch)
    call expect(IMMUTABLE_MISSING, 7, OTHERS, 'the token of another start stays')

    ! reading all that an owner has
    call begin(OTHERS)
    call lease_take_graph(root, 'me', 't1', 'look', token, code, epoch)
    call expect(IMMUTABLE_OK, 8, OTHERS//'L|L8|me|t1|look|blob|'//A//NL// &
        'L|L8|me|t1|look|blob|'//A//NL//'L|L8|me|t1|look|blob|'//B//NL, &
        'roots and what is being stored count, not what is being read')
    call test_assert_equal_str(suite, 'L8', token, 'new token')

    ! file mode and names
    call file_info(root//'/.fx-metadata/leases', info, status)
    call test_assert_equal_int(suite, int(o'600'), iand(info%permissions, int(o'777')), &
        'only the user reads the file')
    call refuse_name('')
    call refuse_name('a|b')
    call refuse_name('a'//NL)
    call refuse_name('a b')
    call refuse_name(repeat('a', 256))

    ! damage
    call refuse_file('R||me|t1|store|blob|'//repeat('g', 64)//NL, 'no hash')
    call refuse_file('R||me|t1|store|blob'//A//'a'//NL, 'no bar before the hash')
    call refuse_file('O|'//A//NL, 'an object without a group')
    call refuse_file('R||me|t1|store|blob|'//A//NL//'O|'//A//NL, 'an object after a single line')
    call refuse_file('G|R||me|t1|store|blob'//NL//'O|'//A(2:)//NL, 'a short hash')
    call refuse_file('X|X1|me|t1|store|blob|'//A//NL, 'an unknown type')
    call refuse_file('PL|P1|me|t1|store|blob|'//A//NL, 'two types')
    call refuse_file('P||me|t1|store|blob|'//A//NL, 'storing without a token')
    call refuse_file('R||me|t1|blob|'//A//NL, 'a missing field')
    call refuse_file('R||me|t1|store|x|blob|'//A//NL, 'an additional field')
    call refuse_file('R||me|t1|store|blob|'//A, 'a last line without end')

    call folder_remove_tree(root, status)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine begin(lines)
        character(len=*), intent(in) :: lines
        call file_write_all(root//'/.fx-metadata/leases', 'fxleases2|7'//NL//lines, status)
    end subroutine begin

    subroutine expect(wanted, number, lines, name)
        integer, intent(in) :: wanted, number
        character(len=*), intent(in) :: lines, name
        character(len=:), allocatable :: text

        call test_assert_equal_int(suite, wanted, code, name//': code')
        call file_read_all(root//'/.fx-metadata/leases', text, status)
        call test_assert_equal_str(suite, 'fxleases2|'//achar(48 + number)//NL//lines, text, name)
        call test_assert_equal_int(suite, number, int(epoch), name//': number of the change')
    end subroutine expect

    subroutine refuse_name(name)
        character(len=*), intent(in) :: name
        call lease_take(root, 'P', name, 't1', 'store', ['blob'], [A], token, code, epoch)
        call test_assert_equal_int(suite, IMMUTABLE_INVALID, code, 'a name that is not allowed')
    end subroutine refuse_name

    subroutine refuse_file(lines, name)
        character(len=*), intent(in) :: lines, name
        call begin(lines)
        call lease_roots(root, 'me', 't1', 'store', ['blob'], [B], code, epoch)
        epoch = 7
        call expect(IMMUTABLE_IO_ERROR, 7, lines, name)
    end subroutine refuse_file

    function without(lines, number) result(rest)
        character(len=*), intent(in) :: lines
        integer, intent(in) :: number
        character(len=:), allocatable :: rest
        integer :: k, first
        first = 1
        do k = 2, number
            first = first + index(lines(first:), NL)
        end do
        rest = lines(:first - 1)//lines(first + index(lines(first:), NL):)
    end function without

end program test_store_leases
