module fortsched_store_leases
    !! Who needs which objects, so that cleaning up keeps them. The file
    !! <root>/.fx-metadata/leases starts with fxleases2 and the number of its
    !! changes. Then each line names one object that is needed,
    !!
    !!     type|token|owner|start|reason|kind|hash
    !!
    !! or many follow one line with what they have in common,
    !!
    !!     G|type|token|owner|start|reason|kind
    !!     O|hash
    !!
    !! The types are R for a root, needed until its owner releases it, and with
    !! a token P for what is being stored and L for what is being read. `start`
    !! tells apart owners of the same name.
    !!
    !! Changes happen under a lock and replace the file in one step, so reading
    !! it needs no lock.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_map, only: str_map_t
    use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_NOT_FOUND
    use fortstd_string, only: builder_t, string_list_t, starts_with
    use fortstd_system, only: file_t, file_read_all, file_remove, file_write_all, folder_exists, &
        folder_list
    use fortsched_immutable_constants, only: IMMUTABLE_OK, IMMUTABLE_IO_ERROR, IMMUTABLE_INVALID, &
        IMMUTABLE_MISSING, IMMUTABLE_UNSUPPORTED
    use fortsched_immutable_manifest, only: immutable_id_valid, IMMUTABLE_BLOB, IMMUTABLE_TREE
    use fortsched_store_files, only: store_durable, store_folder, store_lock, store_unlock
    use fortsched_store_objects, only: object_folder
    implicit none
    private

    integer, parameter :: ID_LEN = 64, OBJECT_LINE = ID_LEN + 3
    integer, parameter :: ENOUGH_FOR_GROUP = 8
    character(len=*), parameter :: NEWLINE = achar(10)
    character(len=*), parameter :: SAFE = 'abcdefghijklmnopqrstuvwxyz'// &
        'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-.:'
    integer, parameter :: TYPE = 1, TOKEN = 2, OWNER = 3, START = 4, REASON = 5, KIND = 6

    type :: group_t
        integer :: edge(7) = 0      ! field k lies between edge(k) and edge(k + 1)
        integer :: id = 0           ! the first hash. The next ones follow line by line
        integer :: n = 0
    end type group_t

    type, public :: leases_t
        private
        character(len=:), allocatable :: root, text
        integer(int64) :: epoch = 0
        type(group_t), allocatable :: groups(:)
        integer :: n = 0
        logical :: outdated = .false.   ! has lines that count no longer
        type(file_t) :: lock
    end type leases_t

    !! The next content of the file. Objects with the same `key` are collected.
    type :: next_t
        type(builder_t) :: text, ids
        character(len=:), allocatable :: key
    end type next_t

    public :: leases_open, leases_close, leases_objects
    public :: lease_roots, lease_roots_end, lease_take, lease_take_graph, lease_end

contains

    ! the file

    subroutine leases_open(root, leases, code)
        !! Nobody else changes the file until `leases_close`. IMMUTABLE_UNSUPPORTED
        !! if this user may not write in the store.
        character(len=*), intent(in) :: root
        type(leases_t), intent(out) :: leases
        integer, intent(out) :: code
        type(status_t) :: status

        code = IMMUTABLE_INVALID
        if (.not. folder_exists(object_folder(root, IMMUTABLE_BLOB))) return
        if (.not. folder_exists(object_folder(root, IMMUTABLE_TREE))) return
        leases%root = root//'/.fx-metadata'
        call store_folder(leases%root, status)
        if (status%ok()) call store_lock(leases%root//'/lock', leases%lock, status, wait=.true.)
        if (.not. status%ok()) then
            code = merge(IMMUTABLE_UNSUPPORTED, IMMUTABLE_IO_ERROR, status%code == STD_ERR_DENIED)
            return
        end if
        call remove_unfinished(leases%root)
        call read_leases(leases, code)
        if (code /= IMMUTABLE_OK) call leases_close(leases)
    end subroutine leases_open

    subroutine leases_close(leases)
        type(leases_t), intent(inout) :: leases
        type(status_t) :: status
        call store_unlock(leases%lock, status)
    end subroutine leases_close

    subroutine remove_unfinished(folder)
        !! What a crash left behind: who holds the lock has none of these.
        character(len=*), intent(in) :: folder
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k

        call folder_list(folder, names, kinds, status)
        do k = 1, names%n
            if (starts_with(names%items(k)%s, 'leases.tmp-')) &
                call file_remove(folder//'/'//names%items(k)%s, status)
        end do
    end subroutine remove_unfinished

    subroutine read_leases(leases, code)
        type(leases_t), intent(inout) :: leases
        integer, intent(out) :: code
        type(status_t) :: status
        type(group_t) :: new
        integer :: first, last, ios
        logical :: grouped, ok

        allocate (leases%groups(64))
        call file_read_all(leases%root//'/leases', leases%text, status)
        if (status%code == STD_ERR_NOT_FOUND) then
            code = IMMUTABLE_OK
            return
        end if
        code = IMMUTABLE_IO_ERROR
        if (.not. status%ok()) return
        associate (text => leases%text)
            last = index(text, NEWLINE) - 1
            if (last < 11) return
            if (text(:10) /= 'fxleases1|' .and. text(:10) /= 'fxleases2|') return
            read (text(11:last), *, iostat=ios) leases%epoch
            if (ios /= 0) return
            grouped = .false.
            do
                first = last + 2
                if (first > len(text)) exit
                last = first + index(text(first:), NEWLINE) - 2
                if (last < first) return
                if (text(first:first) == 'O') then
                    if (.not. grouped .or. .not. is_object(text(first:last))) return
                    if (new%n == 0) new%id = first + 2
                    new%n = new%n + 1
                    leases%groups(leases%n) = new
                    cycle
                end if
                new = group_t()
                grouped = text(first:first) == 'G'
                if (grouped) then
                    call find_fields(text, first + 2, last, new, ok)
                else
                    if (last - first < OBJECT_LINE) return
                    ! the last field is the hash, written like in O|hash
                    if (.not. is_object('O'//text(last - ID_LEN:last))) return
                    call find_fields(text, first, last - ID_LEN - 1, new, ok)
                    new%id = last - ID_LEN + 1
                    new%n = 1
                end if
                if (.not. ok) return
                call append(leases, new)
            end do
        end associate
        call drop_outdated(leases)
        code = IMMUTABLE_OK
    end subroutine read_leases

    pure logical function is_object(line)
        character(len=*), intent(in) :: line
        is_object = .false.
        if (len(line) /= ID_LEN + 2) return
        is_object = line(:2) == 'O|' .and. immutable_id_valid(line(3:))
    end function is_object

    subroutine find_fields(text, first, last, group, ok)
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        type(group_t), intent(inout) :: group
        logical, intent(out) :: ok
        integer :: k, at

        ok = .false.
        group%edge(1) = first - 1
        do k = 2, 6
            at = index(text(group%edge(k - 1) + 1:last), '|')
            if (at == 0) return
            group%edge(k) = group%edge(k - 1) + at
            ! only roots have no token
            if (at == 1 .and. .not. (k == 3 .and. text(first:first) == 'R')) return
        end do
        group%edge(7) = last + 1
        ok = last > group%edge(6) .and. group%edge(2) == first + 1 .and. &
            index('RPL', text(first:first)) > 0 .and. index(text(group%edge(6) + 1:last), '|') == 0
    end subroutine find_fields

    subroutine append(leases, new)
        type(leases_t), intent(inout) :: leases
        type(group_t), intent(in) :: new
        type(group_t), allocatable :: grown(:)

        if (leases%n == size(leases%groups)) then
            allocate (grown(2*leases%n))
            grown(:leases%n) = leases%groups
            call move_alloc(grown, leases%groups)
        end if
        leases%n = leases%n + 1
        leases%groups(leases%n) = new
    end subroutine append

    subroutine drop_outdated(leases)
        !! Until October 2026 action records had leases too, which nobody releases.
        type(leases_t), intent(inout) :: leases
        integer :: k, n

        n = 0
        do k = 1, leases%n
            if (has(leases, k, START, 'fx-action-v1') .or. has(leases, k, OWNER, 'fx-publisher') &
                .or. has(leases, k, OWNER, 'fx-action-files')) cycle
            n = n + 1
            leases%groups(n) = leases%groups(k)
        end do
        leases%outdated = n < leases%n
        leases%n = n
    end subroutine drop_outdated

    pure logical function has(leases, group, field, text)
        type(leases_t), intent(in) :: leases
        integer, intent(in) :: group, field
        character(len=*), intent(in) :: text
        integer :: first, last

        first = leases%groups(group)%edge(field) + 1
        last = leases%groups(group)%edge(field + 1) - 1
        has = .false.
        if (last - first + 1 == len(text)) has = leases%text(first:last) == text
    end function has

    pure logical function belongs(leases, group, owner_name, start_name)
        type(leases_t), intent(in) :: leases
        integer, intent(in) :: group
        character(len=*), intent(in) :: owner_name, start_name
        belongs = has(leases, group, OWNER, owner_name) .and. has(leases, group, START, start_name)
    end function belongs

    ! its next content

    subroutine next_begin(next, leases)
        type(next_t), intent(out) :: next
        type(leases_t), intent(in) :: leases

        call next%text%add('fxleases2|')
        call next%text%add_int(leases%epoch + 1)
        call next%text%add(NEWLINE)
        next%key = ''
    end subroutine next_begin

    subroutine next_add(next, key, id)
        type(next_t), intent(inout) :: next
        character(len=*), intent(in) :: key, id

        if (key /= next%key) then
            call next_flush(next)
            next%key = key
        end if
        call next%ids%add(id)
    end subroutine next_add

    subroutine next_flush(next)
        type(next_t), intent(inout) :: next
        logical :: grouped
        integer :: k

        grouped = next%ids%n >= ENOUGH_FOR_GROUP*ID_LEN
        if (grouped) call next%text%add('G|'//next%key//NEWLINE)
        do k = 1, next%ids%n, ID_LEN
            if (grouped) then
                call next%text%add('O|')
            else
                call next%text%add(next%key//'|')
            end if
            call next%text%add(next%ids%buf(k:k + ID_LEN - 1))
            call next%text%add(NEWLINE)
        end do
        next%ids%n = 0
    end subroutine next_flush

    subroutine next_copy(next, leases, group, key)
        !! The objects of the group, under another `key` if given.
        type(next_t), intent(inout) :: next
        type(leases_t), intent(in) :: leases
        integer, intent(in) :: group
        character(len=*), intent(in), optional :: key
        integer :: k, at

        associate (this => leases%groups(group), text => leases%text)
            do k = 1, this%n
                at = this%id + (k - 1)*OBJECT_LINE
                if (present(key)) then
                    call next_add(next, key, text(at:at + ID_LEN - 1))
                else
                    call next_add(next, text(this%edge(1) + 1:this%edge(7) - 1), &
                        text(at:at + ID_LEN - 1))
                end if
            end do
        end associate
    end subroutine next_copy

    subroutine finish(leases, next, changed, code, epoch)
        !! Writes the file if that is necessary, and gives back the lock. A `code`
        !! that is not IMMUTABLE_OK stays and prevents it.
        type(leases_t), intent(inout) :: leases
        type(next_t), intent(inout) :: next
        logical, intent(in) :: changed
        integer, intent(inout) :: code
        integer(int64), intent(out) :: epoch
        type(status_t) :: status

        if (code == IMMUTABLE_OK .and. (changed .or. leases%outdated)) then
            call next_flush(next)
            call file_write_all(leases%root//'/leases', next%text%buf(:next%text%n), status, &
                permissions=int(o'600'), permanent=store_durable())
            if (status%ok()) then
                leases%epoch = leases%epoch + 1
            else
                code = IMMUTABLE_IO_ERROR
            end if
        end if
        epoch = leases%epoch
        call leases_close(leases)
    end subroutine finish

    ! what others ask

    subroutine leases_objects(leases, ids, trees)
        !! Every object that somebody needs, and whether it is a tree.
        type(leases_t), intent(in) :: leases
        character(len=ID_LEN), allocatable, intent(out) :: ids(:)
        logical, allocatable, intent(out) :: trees(:)
        integer :: g, k, n, at

        n = sum(leases%groups(:leases%n)%n)
        allocate (ids(n), trees(n))
        n = 0
        do g = 1, leases%n
            do k = 1, leases%groups(g)%n
                at = leases%groups(g)%id + (k - 1)*OBJECT_LINE
                n = n + 1
                ids(n) = leases%text(at:at + ID_LEN - 1)
                trees(n) = has(leases, g, KIND, 'tree')
            end do
        end do
    end subroutine leases_objects

    subroutine lease_roots(root, owner_name, start_name, reason_name, kinds, ids, code, epoch, &
            publication)
        !! From now on the owner needs exactly these objects for this reason. With
        !! `publication`, the token of what is being stored, that ends at the
        !! same moment.
        character(len=*), intent(in) :: root, owner_name, start_name, reason_name, kinds(:), ids(:)
        integer, intent(out) :: code
        integer(int64), intent(out) :: epoch
        character(len=*), intent(in), optional :: publication
        type(leases_t) :: leases
        type(next_t) :: next
        type(str_map_t) :: wanted
        integer :: g, k, at, before
        logical :: changed, found

        epoch = 0
        code = IMMUTABLE_INVALID
        if (.not. all_safe(owner_name, start_name, reason_name, kinds, ids)) return
        call leases_open(root, leases, code)
        if (code /= IMMUTABLE_OK) return
        do k = 1, size(ids)
            call wanted%set(trim(kinds(k))//':'//ids(k), int(k, int64))
        end do
        call next_begin(next, leases)
        changed = .false.
        found = .not. present(publication)
        before = 0
        do g = 1, leases%n
            if (belongs(leases, g, owner_name, start_name)) then
                if (has(leases, g, TYPE, 'R') .and. has(leases, g, REASON, reason_name)) then
                    associate (this => leases%groups(g), text => leases%text)
                        do k = 1, this%n
                            at = this%id + (k - 1)*OBJECT_LINE
                            if (.not. wanted%has(text(this%edge(KIND) + 1:this%edge(KIND + 1) - 1) &
                                //':'//text(at:at + ID_LEN - 1))) changed = .true.
                        end do
                        before = before + this%n
                    end associate
                    cycle
                end if
                if (present(publication)) then
                    if (has(leases, g, TYPE, 'P') .and. has(leases, g, TOKEN, publication)) then
                        found = .true.
                        changed = .true.
                        cycle
                    end if
                end if
            end if
            call next_copy(next, leases, g)
        end do
        g = 0
        do k = 1, size(ids)
            if (.not. first_mention(wanted, trim(kinds(k))//':'//ids(k), k)) cycle
            g = g + 1
            call next_add(next, 'R||'//owner_name//'|'//start_name//'|'//reason_name//'|'// &
                trim(kinds(k)), ids(k))
        end do
        if (.not. found) code = IMMUTABLE_IO_ERROR
        call finish(leases, next, changed .or. before /= g, code, epoch)
    end subroutine lease_roots

    logical function first_mention(wanted, name, k)
        !! `wanted` knows the last mention of a name. The others are skipped.
        type(str_map_t), intent(in) :: wanted
        character(len=*), intent(in) :: name
        integer, intent(in) :: k
        integer(int64) :: last
        first_mention = .false.
        if (wanted%get(name, last)) first_mention = last == k
    end function first_mention

    subroutine lease_roots_end(root, owner_name, start_name, reason_name, code, epoch)
        !! It is no error if there are none.
        character(len=*), intent(in) :: root, owner_name, start_name, reason_name
        integer, intent(out) :: code
        integer(int64), intent(out) :: epoch
        type(leases_t) :: leases
        type(next_t) :: next
        integer :: g
        logical :: changed

        epoch = 0
        code = IMMUTABLE_INVALID
        if (.not. (is_safe(owner_name) .and. is_safe(start_name) .and. is_safe(reason_name))) return
        call leases_open(root, leases, code)
        if (code /= IMMUTABLE_OK) return
        call next_begin(next, leases)
        changed = .false.
        do g = 1, leases%n
            if (belongs(leases, g, owner_name, start_name) .and. has(leases, g, TYPE, 'R') .and. &
                has(leases, g, REASON, reason_name)) then
                changed = .true.
            else
                call next_copy(next, leases, g)
            end if
        end do
        call finish(leases, next, changed, code, epoch)
    end subroutine lease_roots_end

    subroutine lease_take(root, letter, owner_name, start_name, reason_name, kinds, ids, &
            token_text, code, epoch)
        !! `letter` is P or L. The objects need not be there yet.
        character(len=*), intent(in) :: root, letter, owner_name, start_name, reason_name, &
            kinds(:), ids(:)
        character(len=:), allocatable, intent(out) :: token_text
        integer, intent(out) :: code
        integer(int64), intent(out) :: epoch
        type(leases_t) :: leases
        type(next_t) :: next
        integer :: k

        epoch = 0
        code = IMMUTABLE_INVALID
        if (.not. all_safe(owner_name, start_name, reason_name, kinds, ids)) return
        call leases_open(root, leases, code)
        if (code /= IMMUTABLE_OK) return
        call new_token(leases, letter, token_text)
        call next_begin(next, leases)
        do k = 1, leases%n
            call next_copy(next, leases, k)
        end do
        do k = 1, size(ids)
            call next_add(next, letter//'|'//token_text//'|'//owner_name//'|'//start_name//'|'// &
                reason_name//'|'//trim(kinds(k)), ids(k))
        end do
        call finish(leases, next, .true., code, epoch)
    end subroutine lease_take

    subroutine lease_take_graph(root, owner_name, start_name, reason_name, token_text, code, epoch)
        !! A lease for reading all that this owner needs or stores now.
        !! IMMUTABLE_MISSING if that is nothing.
        character(len=*), intent(in) :: root, owner_name, start_name, reason_name
        character(len=:), allocatable, intent(out) :: token_text
        integer, intent(out) :: code
        integer(int64), intent(out) :: epoch
        type(leases_t) :: leases
        type(next_t) :: next
        integer :: g
        logical :: found

        epoch = 0
        code = IMMUTABLE_INVALID
        if (.not. (is_safe(owner_name) .and. is_safe(start_name) .and. is_safe(reason_name))) return
        call leases_open(root, leases, code)
        if (code /= IMMUTABLE_OK) return
        call new_token(leases, 'L', token_text)
        call next_begin(next, leases)
        do g = 1, leases%n
            call next_copy(next, leases, g)
        end do
        found = .false.
        do g = 1, leases%n
            if (has(leases, g, TYPE, 'L') .or. .not. belongs(leases, g, owner_name, start_name)) cycle
            found = .true.
            associate (this => leases%groups(g))
                call next_copy(next, leases, g, 'L|'//token_text//'|'//owner_name//'|'// &
                    start_name//'|'//reason_name//'|'// &
                    leases%text(this%edge(KIND) + 1:this%edge(KIND + 1) - 1))
            end associate
        end do
        if (.not. found) code = IMMUTABLE_MISSING
        call finish(leases, next, .true., code, epoch)
    end subroutine lease_take_graph

    subroutine lease_end(root, owner_name, start_name, token_text, code, epoch)
        character(len=*), intent(in) :: root, owner_name, start_name, token_text
        integer, intent(out) :: code
        integer(int64), intent(out) :: epoch
        type(leases_t) :: leases
        type(next_t) :: next
        integer :: g
        logical :: found

        epoch = 0
        call leases_open(root, leases, code)
        if (code /= IMMUTABLE_OK) return
        call next_begin(next, leases)
        found = .false.
        do g = 1, leases%n
            if (has(leases, g, TOKEN, token_text) .and. .not. has(leases, g, TYPE, 'R') .and. &
                belongs(leases, g, owner_name, start_name)) then
                found = .true.
            else
                call next_copy(next, leases, g)
            end if
        end do
        if (.not. found) code = IMMUTABLE_MISSING
        call finish(leases, next, .true., code, epoch)
    end subroutine lease_end

    subroutine new_token(leases, letter, token_text)
        type(leases_t), intent(in) :: leases
        character(len=*), intent(in) :: letter
        character(len=:), allocatable, intent(out) :: token_text
        character(len=24) :: number
        write (number, '(i0)') leases%epoch + 1
        token_text = letter//trim(number)
    end subroutine new_token

    pure logical function is_safe(text)
        !! Usable as a field.
        character(len=*), intent(in) :: text
        is_safe = len(text) > 0 .and. len(text) < 256 .and. verify(text, SAFE) == 0
    end function is_safe

    pure logical function all_safe(owner_name, start_name, reason_name, kinds, ids)
        character(len=*), intent(in) :: owner_name, start_name, reason_name, kinds(:), ids(:)
        integer :: k

        all_safe = size(ids) > 0 .and. size(kinds) == size(ids) .and. is_safe(owner_name) .and. &
            is_safe(start_name) .and. is_safe(reason_name)
        if (.not. all_safe) return
        do k = 1, size(ids)
            all_safe = is_safe(trim(kinds(k))) .and. immutable_id_valid(ids(k))
            if (.not. all_safe) return
        end do
    end function all_safe

end module fortsched_store_leases
