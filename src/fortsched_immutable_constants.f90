module fortsched_immutable_constants
    implicit none
    private

    integer, parameter, public :: IMMUTABLE_OK = 0
    integer, parameter, public :: IMMUTABLE_IO_ERROR = 1
    integer, parameter, public :: IMMUTABLE_INVALID = 2
    integer, parameter, public :: IMMUTABLE_MISSING = 3
    ! Reading a damaged object returns this. Storing its content again repairs it.
    integer, parameter, public :: IMMUTABLE_CORRUPT = 4
    integer, parameter, public :: IMMUTABLE_UNSUPPORTED = 5
end module fortsched_immutable_constants
