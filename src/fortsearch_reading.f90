module fortsearch_reading
    !! The rounds in which a question reads blocks. What is wanted is collected
    !! and then read at once. All bytes stay until the question is answered.
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_BUSY
    use fortsearch_storage, only: block_reader_t, range_t
    implicit none
    private
    public :: want, fetch

    integer, parameter :: ROUNDS_MAX = 40

    type :: round_t
        integer(int8), allocatable :: bytes(:)
    end type round_t

    type, public :: reading_t
        integer :: rounds = 0, requests = 0
        integer(int64) :: bytes = 0
        integer(int64) :: most_bytes = huge(0_int64)
        type(round_t) :: round(ROUNDS_MAX)
        ! For the next round:
        integer, private :: n = 0
        integer(int64) :: wanted = 0
        type(range_t), allocatable, private :: range(:)
    end type reading_t

contains

    subroutine want(r, file, place, length, gap, at)
        !! `at` is where the bytes will be in the next round. They join the
        !! range before them if it ends at most `gap` bytes in front of them or
        !! has them already.
        type(reading_t), intent(inout) :: r
        character(len=*), intent(in) :: file
        integer(int64), intent(in) :: place, length, gap
        integer(int64), intent(out) :: at
        type(range_t), allocatable :: grown(:)
        integer(int64) :: behind
        if (.not. allocated(r%range)) allocate (r%range(64))
        if (r%n > 0) then
            associate (last => r%range(r%n))
                behind = place - last%first - last%length
                if (behind + length == 0 .and. place >= last%first .and. last%file == file) then
                    at = last%place + place - last%first
                    return
                end if
                if (behind >= 0 .and. behind <= gap .and. last%file == file) then
                    at = last%place + place - last%first
                    last%length = place + length - last%first
                    r%wanted = r%wanted + behind + length
                    return
                end if
            end associate
        end if
        if (r%n == size(r%range)) then
            allocate (grown(2 * r%n))
            grown(:r%n) = r%range
            call move_alloc(grown, r%range)
        end if
        r%n = r%n + 1
        r%range(r%n) = range_t(file, place, length, r%wanted)
        at = r%wanted
        r%wanted = r%wanted + length
    end subroutine want

    subroutine fetch(r, reader, status)
        !! One round, or none if nothing is wanted.
        type(reading_t), intent(inout) :: r
        class(block_reader_t), intent(inout) :: reader
        type(status_t), intent(out) :: status
        if (r%n == 0) return
        if (r%bytes + r%wanted > r%most_bytes .or. r%rounds == ROUNDS_MAX) then
            status = status_fail(STD_ERR_BUSY, 'the words of the question are too frequent')
            return
        end if
        r%rounds = r%rounds + 1
        allocate (r%round(r%rounds)%bytes(r%wanted))
        call reader%read(r%range(:r%n), r%round(r%rounds)%bytes, status)
        r%requests = r%requests + r%n
        r%bytes = r%bytes + r%wanted
        r%n = 0
        r%wanted = 0
    end subroutine fetch

end module fortsearch_reading
