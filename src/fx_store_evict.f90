module fx_store_evict
    !! Keeps the store below a size limit.
    !!
    !! Computers share a store on file systems whose locks hold only on one of
    !! them, so this takes no lock. It is safe because of three facts. A reader
    !! checks the hash of what it reads, so a removed object is only a miss.
    !! Whoever uses an object or a record again renews its time. Nothing used
    !! within the grace period is removed. Several computers may do this at the
    !! same time.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_map, only: str_map_t
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t, ends_with, starts_with
    use fortstd_system, only: folder_t, file_info_t, file_exists, file_info, &
        file_read_all, file_remove, file_write_all, folder_close, folder_list, &
        folder_open, folder_remove_tree, time_now, KIND_FILE
    use fx_action_files, only: record_read, RECORD_OK
    use fx_action_result_record, only: action_result_record_parse, &
        ACTION_RECORD_BOUND, ACTION_RECORD_CONFLICT
    use fx_immutable_manifest, only: immutable_id_valid
    use fx_store_files, only: store_folder
    implicit none
    private

    integer, parameter, public :: EVICT_OK = 0, EVICT_ERROR = 1, EVICT_UNSUPPORTED = 2

    integer, parameter :: ID_LEN = 64
    integer(int64), parameter :: SECOND = 1000000000_int64
    character(len=*), parameter :: NEWLINE = achar(10)
    character(len=*), parameter :: BLOBS = '/blobs/sha256', TREES = '/trees/sha256', &
        ACTIONS = '/actions/sha256', METADATA = '/.fx-metadata'

    !! All ages in seconds.
    type, public :: evict_limits_t
        integer(int64) :: most = huge(0_int64)      ! bytes that may stay
        integer(int64) :: aim = huge(0_int64)       ! bytes to reach once there are more
        integer(int64) :: grace = 0                 ! what was used later is not touched
        integer(int64) :: leftover_age = 0          ! of files that a crash left behind
        integer(int64) :: longest_unused = 0        ! for records, 0 without a limit
    end type evict_limits_t

    type, public :: evict_stats_t
        integer(int64) :: bytes_before = 0, bytes_after = 0
        integer(int64) :: records = 0, records_removed = 0, objects_removed = 0, &
            leftovers_removed = 0
    end type evict_stats_t

    type :: object_t
        character(len=ID_LEN) :: id = ''
        logical :: is_tree = .false., recent = .false., leased = .false., &
            reached = .false.
        type(file_info_t) :: info
        integer :: first = 1, last = 0              ! of its entries in `children`
    end type object_t

    type :: record_t
        character(len=ID_LEN) :: key = ''
        type(file_info_t) :: info
        integer :: trees(2) = 0
        logical :: removed = .false.
    end type record_t

    type :: scan_t
        character(len=:), allocatable :: root
        integer(int64) :: now = 0                   ! seconds
        type(evict_limits_t) :: limits
        type(evict_stats_t) :: stats
        type(object_t), allocatable :: objects(:)
        integer :: n_objects = 0
        type(str_map_t) :: index                    ! kind and hash -> object
        type(record_t), allocatable :: records(:)   ! removable first, in the order of removal
        integer :: n_records = 0, n_overdue = 0, n_removable = 0
        integer, allocatable :: children(:)
        integer :: n_children = 0
    end type scan_t

    interface
        integer(c_int) function c_locks_hold(root) &
                bind(C, name='fx_immutable_gc_supported')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: root(*)
        end function c_locks_hold
    end interface

    public :: store_evict, store_evict_due

contains

    subroutine store_evict(root, limits, stats, code)
        !! Removes records in the order of their last use, those that were never
        !! used again first, until the objects of the others fit. Then it removes
        !! the objects that no record and no lease needs.
        character(len=*), intent(in) :: root
        type(evict_limits_t), intent(in) :: limits
        type(evict_stats_t), intent(out) :: stats
        integer, intent(out) :: code
        type(scan_t) :: scan
        logical :: ok

        code = supported(root)
        if (code /= EVICT_OK) return
        code = EVICT_ERROR
        scan%root = root
        scan%now = time_now()/SECOND
        scan%limits = limits
        allocate (scan%objects(1024), scan%records(256), scan%children(1024))
        call find_objects(scan, BLOBS, .false., ok)
        if (ok) call find_objects(scan, TREES, .true., ok)
        scan%stats%bytes_before = sum(scan%objects(:scan%n_objects)%info%occupied)
        scan%stats%bytes_after = scan%stats%bytes_before
        if (ok) call find_records(scan, ok)
        if (ok .and. (scan%stats%bytes_before > limits%most .or. scan%n_overdue > 0)) then
            call find_leases(scan, ok)
            if (ok) then
                call read_trees(scan)
                call remove_records(scan, records_to_remove(scan))
                call reach(scan, 1)
                call remove_objects(scan)
            end if
        end if
        stats = scan%stats
        if (ok) code = EVICT_OK
    end subroutine store_evict

    subroutine store_evict_due(root, interval, due)
        !! At most once per `interval` seconds and store. Two computers may both
        !! find it due, which only costs time.
        character(len=*), intent(in) :: root
        integer(int64), intent(in) :: interval
        logical, intent(out) :: due
        character(len=:), allocatable :: stamp
        type(file_info_t) :: info
        type(status_t) :: status
        integer(int64) :: age

        due = .false.
        if (supported(root) /= EVICT_OK) return
        stamp = root//METADATA//'/evict-stamp'
        call file_info(stamp, info, status)
        if (status%ok()) then
            age = time_now()/SECOND - info%modified/SECOND
            if (age >= 0 .and. age < interval) return
        end if
        call store_folder(root//METADATA, status)
        if (status%ok()) call file_write_all(stamp, '', status, permissions=int(o'644'))
        due = status%ok()
    end subroutine store_evict_due

    integer function supported(root)
        character(len=*), intent(in) :: root
        select case (c_locks_hold(root//c_null_char))
        case (0); supported = EVICT_UNSUPPORTED
        case (1:); supported = EVICT_OK
        case default; supported = EVICT_ERROR
        end select
    end function supported

    ! what is there

    subroutine find_objects(scan, kind, is_tree, ok)
        type(scan_t), intent(inout) :: scan
        character(len=*), intent(in) :: kind
        logical, intent(in) :: is_tree
        logical, intent(out) :: ok
        type(string_list_t) :: shards, names
        type(folder_t) :: folder
        type(file_info_t) :: info
        integer :: k, m

        call list_shards(scan%root//kind, shards, ok)
        do k = 1, shards%n
            call open_shard(scan, scan%root//kind//'/'//shards%items(k)%s, folder, names, ok)
            if (.not. ok) return
            do m = 1, names%n
                if (.not. immutable_id_valid(names%items(m)%s)) cycle
                if (.not. ordinary_file(names%items(m)%s, folder, info)) cycle
                call add_object(scan, names%items(m)%s, is_tree, info)
            end do
            call close_shard(folder)
        end do
    end subroutine find_objects

    subroutine add_object(scan, id, is_tree, info)
        type(scan_t), intent(inout) :: scan
        character(len=*), intent(in) :: id
        logical, intent(in) :: is_tree
        type(file_info_t), intent(in) :: info
        type(object_t), allocatable :: grown(:)

        if (scan%n_objects == size(scan%objects)) then
            allocate (grown(2 * scan%n_objects))
            grown(:scan%n_objects) = scan%objects
            call move_alloc(grown, scan%objects)
        end if
        scan%n_objects = scan%n_objects + 1
        associate (new => scan%objects(scan%n_objects))
            new%id = id
            new%is_tree = is_tree
            new%info = info
            new%recent = info%modified/SECOND > scan%now - scan%limits%grace
        end associate
        call scan%index%set(object_name(id, is_tree), int(scan%n_objects, int64))
    end subroutine add_object

    subroutine find_records(scan, ok)
        !! A record whose text makes no sense counts as overdue.
        type(scan_t), intent(inout) :: scan
        logical, intent(out) :: ok
        type(string_list_t) :: shards, names, order
        type(record_t), allocatable :: found(:), grown(:)
        type(record_t) :: new
        type(folder_t) :: folder
        character(len=:), allocatable :: shard
        logical :: valid, reused
        integer :: k, m, at

        allocate (found(1024))
        call list_shards(scan%root//ACTIONS, shards, ok)
        do k = 1, shards%n
            shard = scan%root//ACTIONS//'/'//shards%items(k)%s
            call open_shard(scan, shard, folder, names, ok)
            if (.not. ok) return
            do m = 1, names%n
                associate (name => names%items(m)%s)
                    if (.not. immutable_id_valid(name)) cycle
                    if (.not. ordinary_file(name, folder, new%info)) cycle
                    new%key = name
                    reused = file_exists(name//'.hot', folder)
                end associate
                call read_record(scan, new, valid)
                if (order%n == size(found)) then
                    allocate (grown(2 * size(found)))
                    grown(:size(found)) = found
                    call move_alloc(grown, found)
                end if
                found(order%n + 1) = new
                call order%push(removal_place(scan, new, valid, reused, order%n + 1))
            end do
            call close_shard(folder)
        end do
        call order%sort()
        scan%n_records = order%n
        scan%stats%records = order%n
        deallocate (scan%records)
        allocate (scan%records(order%n))
        do k = 1, order%n
            associate (text => order%items(k)%s)
                read (text(len(text) - 9:), '(i10)') at
                scan%records(k) = found(at)
                if (text(1:1) == '0') scan%n_overdue = k
                if (text(1:1) /= '9') scan%n_removable = k
            end associate
        end do
    end subroutine find_records

    function removal_place(scan, record, valid, reused, number) result(text)
        !! Sorted, these texts give the order in which records may go. Those that
        !! start with 0 go in any case and those with 9 stay.
        type(scan_t), intent(in) :: scan
        type(record_t), intent(in) :: record
        logical, intent(in) :: valid, reused
        integer, intent(in) :: number
        character(len=:), allocatable :: text
        character(len=30) :: tail
        character :: class
        integer(int64) :: unused

        unused = scan%now - record%info%modified/SECOND
        class = merge('2', '1', reused)
        if (scan%limits%longest_unused > 0 .and. unused >= scan%limits%longest_unused) class = '0'
        if (.not. valid) class = '0'
        if (unused < scan%limits%grace) class = '9'
        write (tail, '(i20.20)') max(0_int64, record%info%modified)
        text = class//tail(:20)//record%key
        write (tail, '(i10)') number
        text = text//tail(:10)
    end function removal_place

    subroutine read_record(scan, record, valid)
        type(scan_t), intent(in) :: scan
        type(record_t), intent(inout) :: record
        logical, intent(out) :: valid
        character(len=:), allocatable :: text
        character(len=ID_LEN) :: ids(3)
        integer :: code, status, k

        record%trees = 0
        ids = ''
        call record_read(scan%root, record%key, text, code, used=.false.)
        status = 0
        if (code == RECORD_OK) call action_result_record_parse(text, record%key, ids(1), &
            ids(2:3), status)
        valid = status == ACTION_RECORD_BOUND .or. status == ACTION_RECORD_CONFLICT
        if (.not. valid) return
        if (status == ACTION_RECORD_CONFLICT) ids(1:2) = ids(2:3)
        do k = 1, merge(1, 2, status == ACTION_RECORD_BOUND)
            record%trees(k) = object_of(scan, ids(k), .true.)
        end do
    end subroutine read_record

    subroutine read_trees(scan)
        !! The entries of each tree: kind, mode, role, path and hash, separated by
        !! tabs. A tree that cannot be read has none.
        type(scan_t), intent(inout) :: scan
        character(len=*), parameter :: HEADER = 'FXTREE1'//NEWLINE
        character(len=:), allocatable :: text
        integer, allocatable :: grown(:)
        type(status_t) :: status
        integer :: k, first, last, child

        do k = 1, scan%n_objects
            if (.not. scan%objects(k)%is_tree) cycle
            scan%objects(k)%first = scan%n_children + 1
            scan%objects(k)%last = scan%n_children
            call file_read_all(object_path(scan%root, scan%objects(k)), text, status)
            if (.not. status%ok() .or. .not. starts_with(text, HEADER)) cycle
            first = len(HEADER) + 1
            do while (first <= len(text))
                last = first + index(text(first:), NEWLINE) - 2
                if (last < first) exit
                if (last - first > ID_LEN) then
                    child = object_of(scan, text(last - ID_LEN + 1:last), text(first:first) == 'T')
                    if (child > 0) then
                        if (scan%n_children == size(scan%children)) then
                            allocate (grown(2 * scan%n_children))
                            grown(:scan%n_children) = scan%children
                            call move_alloc(grown, scan%children)
                        end if
                        scan%n_children = scan%n_children + 1
                        scan%children(scan%n_children) = child
                    end if
                end if
                first = last + 2
            end do
            scan%objects(k)%last = scan%n_children
        end do
    end subroutine read_trees

    subroutine find_leases(scan, ok)
        !! Objects that others than the action records need. Older versions kept
        !! leases for the records too, which count no longer. If the file is there
        !! but cannot be read, nothing may be removed.
        type(scan_t), intent(inout) :: scan
        logical, intent(out) :: ok
        character(len=:), allocatable :: text
        character(len=ID_LEN) :: fields(8)
        type(status_t) :: status
        integer :: first, last, n
        logical :: counts, is_tree

        call file_read_all(scan%root//METADATA//'/leases', text, status)
        ok = status%ok() .or. status%code == STD_ERR_NOT_FOUND
        counts = .false.
        is_tree = .false.
        first = 1
        do while (first <= len(text))
            last = index(text(first:), NEWLINE)
            last = merge(first + last - 2, len(text), last > 0)
            call split_lease(text(first:last), fields, n)
            first = last + 2
            if (n == 2 .and. fields(1) == 'O') then
                if (counts) call lease(fields(2), is_tree)
            else if (n == 7 .and. fields(1) == 'G') then
                ! G|type|token|owner|start|reason|kind, one O|hash per object follows
                counts = needed(fields(4), fields(5)) .and. is_kind(fields(7))
                is_tree = fields(7) == 'tree'
            else if (n == 7) then
                ! type|token|owner|start|reason|kind|hash
                if (needed(fields(3), fields(4)) .and. is_kind(fields(6))) &
                    call lease(fields(7), fields(6) == 'tree')
            end if
        end do

    contains

        subroutine lease(id, tree)
            character(len=*), intent(in) :: id
            logical, intent(in) :: tree
            integer :: k
            k = object_of(scan, id, tree)
            if (k > 0) scan%objects(k)%leased = .true.
        end subroutine lease

        pure logical function needed(owner, start)
            character(len=*), intent(in) :: owner, start
            needed = start /= 'fx-action-v1' .and. owner /= 'fx-publisher' .and. &
                owner /= 'fx-action-files'
        end function needed

        pure logical function is_kind(text)
            character(len=*), intent(in) :: text
            is_kind = text == 'blob' .or. text == 'tree'
        end function is_kind

    end subroutine find_leases

    subroutine split_lease(line, fields, n)
        !! Longer fields are cut, which only ones without a meaning here are.
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: fields(:)
        integer, intent(out) :: n
        integer :: k, first

        fields = ''
        n = 1
        first = 1
        do k = 1, len(line) + 1
            if (k <= len(line)) then
                if (line(k:k) /= '|') cycle
            end if
            if (n <= size(fields)) fields(n) = line(first:k - 1)
            first = k + 1
            if (k <= len(line)) n = n + 1
        end do
    end subroutine split_lease

    ! what stays

    integer function records_to_remove(scan) result(n)
        !! The smallest number from the start of the list with which the rest fits.
        type(scan_t), intent(inout) :: scan
        integer :: high, middle

        n = scan%n_overdue
        if (scan%stats%bytes_before <= scan%limits%most) return
        high = scan%n_removable
        do while (n < high)
            middle = n + (high - n)/2
            call reach(scan, middle + 1)
            if (kept_bytes(scan) <= scan%limits%aim) then
                high = middle
            else
                n = middle + 1
            end if
        end do
    end function records_to_remove

    subroutine reach(scan, first)
        !! Marks what the leases and the records from `first` on need.
        type(scan_t), intent(inout) :: scan
        integer, intent(in) :: first
        integer, allocatable :: waiting(:)
        integer :: k, m, n

        allocate (waiting(max(1, scan%n_objects)))
        n = 0
        scan%objects%reached = .false.
        do k = 1, scan%n_objects
            if (scan%objects(k)%leased) call add(k)
        end do
        do k = first, scan%n_records
            if (scan%records(k)%removed) cycle
            do m = 1, 2
                call add(scan%records(k)%trees(m))
            end do
        end do
        do while (n > 0)
            k = waiting(n)
            n = n - 1
            do m = scan%objects(k)%first, scan%objects(k)%last
                call add(scan%children(m))
            end do
        end do

    contains

        subroutine add(object)
            integer, intent(in) :: object
            if (object == 0) return
            if (scan%objects(object)%reached) return
            scan%objects(object)%reached = .true.
            n = n + 1
            waiting(n) = object
        end subroutine add

    end subroutine reach

    pure integer(int64) function kept_bytes(scan)
        type(scan_t), intent(in) :: scan
        integer :: k
        kept_bytes = 0
        do k = 1, scan%n_objects
            associate (object => scan%objects(k))
                if (object%reached .or. object%recent) &
                    kept_bytes = kept_bytes + object%info%occupied
            end associate
        end do
    end function kept_bytes

    ! removal

    subroutine remove_records(scan, n)
        type(scan_t), intent(inout) :: scan
        integer, intent(in) :: n
        character(len=:), allocatable :: path
        type(status_t) :: status
        integer :: k

        do k = 1, n
            path = scan%root//ACTIONS//'/'//scan%records(k)%key(1:2)//'/'//scan%records(k)%key
            call remove_unchanged(path, scan%records(k)%info, scan%records(k)%removed)
            if (.not. scan%records(k)%removed) cycle
            scan%stats%records_removed = scan%stats%records_removed + 1
            call file_remove(path//'.hot', status)
        end do
    end subroutine remove_records

    subroutine remove_objects(scan)
        type(scan_t), intent(inout) :: scan
        logical :: removed
        integer :: k

        do k = 1, scan%n_objects
            associate (object => scan%objects(k))
                if (object%reached .or. object%recent) cycle
                call remove_unchanged(object_path(scan%root, object), object%info, removed)
                if (.not. removed) cycle
                scan%stats%objects_removed = scan%stats%objects_removed + 1
                scan%stats%bytes_after = scan%stats%bytes_after - object%info%occupied
            end associate
        end do
    end subroutine remove_objects

    subroutine remove_unchanged(path, before, removed)
        !! What was renewed or replaced meanwhile is in use again and stays.
        character(len=*), intent(in) :: path
        type(file_info_t), intent(in) :: before
        logical, intent(out) :: removed
        type(file_info_t) :: now
        type(status_t) :: status

        removed = .false.
        call file_info(path, now, status, follow=.false.)
        if (.not. status%ok()) return
        if (now%device /= before%device .or. now%id /= before%id .or. &
            now%modified /= before%modified) return
        call file_remove(path, status)
        removed = status%ok()
    end subroutine remove_unchanged

    ! folders and names

    subroutine list_shards(path, shards, ok)
        !! The folders with the first two digits of the hashes.
        character(len=*), intent(in) :: path
        type(string_list_t), intent(out) :: shards
        logical, intent(out) :: ok
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k

        call folder_list(path, names, kinds, status)
        ok = status%ok() .or. status%code == STD_ERR_NOT_FOUND
        do k = 1, names%n
            if (len(names%items(k)%s) /= 2 .or. kinds(k) == KIND_FILE) cycle
            call shards%push(names%items(k)%s)
        end do
    end subroutine list_shards

    subroutine open_shard(scan, path, folder, names, ok)
        !! Opens and lists it, and removes what crashed writers left there.
        type(scan_t), intent(inout) :: scan
        character(len=*), intent(in) :: path
        type(folder_t), intent(out) :: folder
        type(string_list_t), intent(out) :: names
        logical, intent(out) :: ok
        integer, allocatable :: kinds(:)
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: k

        call folder_open(folder, path, status)
        if (status%ok()) then
            call folder_list('.', names, kinds, status, folder)
            if (.not. status%ok()) call close_shard(folder)
        end if
        ok = status%ok()
        if (.not. ok) return
        do k = 1, names%n
            if (.not. is_leftover(names%items(k)%s)) cycle
            call file_info(names%items(k)%s, info, status, folder, follow=.false.)
            if (.not. status%ok()) cycle
            if (scan%now - info%modified/SECOND < scan%limits%leftover_age) cycle
            call folder_remove_tree(names%items(k)%s, status, folder)
            if (status%ok()) scan%stats%leftovers_removed = scan%stats%leftovers_removed + 1
        end do
    end subroutine open_shard

    subroutine close_shard(folder)
        type(folder_t), intent(inout) :: folder
        type(status_t) :: status
        call folder_close(folder, status)
    end subroutine close_shard

    pure logical function is_leftover(name)
        !! Temporary files and folders, and the locks of records, which contain
        !! nothing.
        character(len=*), intent(in) :: name
        is_leftover = starts_with(name, '.fx-owned-') .or. starts_with(name, '.fx-copy-') .or. &
            starts_with(name, '.tmp.') .or. index(name, '.tmp-') > 0 .or. &
            (len(name) == ID_LEN + 5 .and. ends_with(name, '.lock'))
    end function is_leftover

    logical function ordinary_file(name, folder, info)
        character(len=*), intent(in) :: name
        type(folder_t), intent(in) :: folder
        type(file_info_t), intent(out) :: info
        type(status_t) :: status
        call file_info(name, info, status, folder, follow=.false.)
        ordinary_file = status%ok() .and. info%kind == KIND_FILE
    end function ordinary_file

    integer function object_of(scan, id, is_tree) result(object)
        !! 0 if the store does not have it.
        type(scan_t), intent(in) :: scan
        character(len=*), intent(in) :: id
        logical, intent(in) :: is_tree
        integer(int64) :: found
        object = 0
        if (scan%index%get(object_name(id, is_tree), found)) object = int(found)
    end function object_of

    pure function object_name(id, is_tree) result(name)
        character(len=*), intent(in) :: id
        logical, intent(in) :: is_tree
        character(len=1 + len(id)) :: name
        name = merge('T', 'B', is_tree)//id
    end function object_name

    pure function object_path(root, object) result(path)
        character(len=*), intent(in) :: root
        type(object_t), intent(in) :: object
        character(len=len(root) + len(BLOBS) + 4 + ID_LEN) :: path
        path = root//merge(TREES, BLOBS, object%is_tree)//'/'//object%id(1:2)//'/'//object%id
    end function object_path

end module fx_store_evict
