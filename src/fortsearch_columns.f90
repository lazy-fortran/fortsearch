module fortsearch_columns
    !! One number for each page or other thing, in groups of 128: smallest and
    !! largest number, then what each one has above the smallest.
    !!
    !! Bytes: count, place of each group behind the places (8 bytes each), the groups.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t, add_bytes, add_number, add_long, read_number, long_at
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    implicit none
    private
    public :: column_add, column_finish, column_open, column_group, column_range, column_last_not_above

    type, public :: column_writer_t
        type(bytes_t) :: places, groups
        integer(int64) :: waiting(PACK_MAX) = 0
        integer(int64) :: count = 0
    end type column_writer_t

    type, public :: column_t
        integer(int64) :: count = 0, groups = 0
        integer(int64) :: places = 0, first = 0, last = 0
    end type column_t

contains

    subroutine column_add(w, value)
        !! Not negative. The numbers of a group differ by less than 2**31.
        type(column_writer_t), intent(inout) :: w
        integer(int64), intent(in) :: value
        integer :: k
        k = int(mod(w%count, int(PACK_MAX, int64))) + 1
        w%waiting(k) = value
        w%count = w%count + 1
        if (k == PACK_MAX) call write_group(w, k)
    end subroutine column_add

    subroutine write_group(w, n)
        type(column_writer_t), intent(inout) :: w
        integer, intent(in) :: n
        integer(int32) :: above(PACK_MAX)
        integer(int64) :: low, high
        low = minval(w%waiting(:n))
        high = min(maxval(w%waiting(:n)), low + huge(0_int32))
        above = 0
        above(:n) = int(min(w%waiting(:n), high) - low, int32)
        call add_long(w%places, w%groups%n)
        call add_number(w%groups, low)
        call add_number(w%groups, high - low)
        if (high > low) call pack_numbers(w%groups, above, n)
    end subroutine write_group

    subroutine column_finish(w, a)
        type(column_writer_t), intent(inout) :: w
        type(bytes_t), intent(inout) :: a
        integer :: k
        k = int(mod(w%count, int(PACK_MAX, int64)))
        if (k > 0) call write_group(w, k)
        call add_long(a, w%count)
        if (w%count == 0) return
        call add_bytes(a, w%places%b(:w%places%n))
        call add_bytes(a, w%groups%b(:w%groups%n))
    end subroutine column_finish

    pure subroutine column_open(b, first, last, c, ok)
        !! The column in the bytes first + 1 to last.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: first, last
        type(column_t), intent(out) :: c
        logical, intent(out) :: ok
        ok = .false.
        if (first < 0 .or. last > size(b, kind=int64) .or. last - first < 8) return
        c%count = long_at(b, first)
        if (c%count < 0 .or. c%count > shiftl(last - first, 7)) return
        c%groups = (c%count + PACK_MAX - 1) / PACK_MAX
        c%places = first + 8
        c%first = c%places + 8 * c%groups
        c%last = last
        ok = c%first <= last
    end subroutine column_open

    pure subroutine column_range(b, c, group, low, high, place)
        !! Smallest and largest number of a group, counted from 0, and where
        !! the rest stands. -1 and -1 if the bytes are damaged.
        integer(int8), intent(in), contiguous :: b(:)
        type(column_t), intent(in) :: c
        integer(int64), intent(in) :: group
        integer(int64), intent(out) :: low, high, place
        low = -1
        high = -1
        place = long_at(b, c%places + 8 * group)
        if (place < 0 .or. place >= c%last - c%first) return
        place = place + c%first
        call read_number(b, place, low)
        call read_number(b, place, high)
        if (low < 0 .or. high < 0) then
            low = -1
            high = -1
        else
            high = low + high
        end if
    end subroutine column_range

    pure subroutine column_group(b, c, group, values, ok)
        !! The numbers of a group, counted from 0.
        integer(int8), intent(in), contiguous :: b(:)
        type(column_t), intent(in) :: c
        integer(int64), intent(in) :: group
        integer(int64), intent(out) :: values(PACK_MAX)
        logical, intent(out) :: ok
        integer(int32) :: above(PACK_MAX)
        integer(int64) :: low, high, place
        integer :: n
        values = -1
        ok = .false.
        if (group < 0 .or. group >= c%groups) return
        call column_range(b, c, group, low, high, place)
        if (low < 0) return
        n = int(min(int(PACK_MAX, int64), c%count - group * PACK_MAX))
        above = 0
        ok = .true.
        if (high > low) call unpack_numbers(b, place, above, n, ok)
        values(:n) = low + above(:n)
    end subroutine column_group

    pure subroutine column_last_not_above(b, c, value, number, found, next)
        !! In a column that rises: which element, from 0, is the last that is
        !! not above `value`, what it is, and the next one, or -1.
        integer(int8), intent(in), contiguous :: b(:)
        type(column_t), intent(in) :: c
        integer(int64), intent(in) :: value
        integer(int64), intent(out) :: number, found, next
        integer(int64) :: values(PACK_MAX), low, high, middle, smallest, largest, place
        integer :: k
        logical :: ok
        number = -1
        found = -1
        next = -1
        low = 0
        high = c%groups
        do while (high - low > 1)
            middle = (low + high) / 2
            call column_range(b, c, middle, smallest, largest, place)
            if (smallest <= value) then
                low = middle
            else
                high = middle
            end if
        end do
        call column_group(b, c, low, values, ok)
        if (.not. ok) return
        k = count(values >= 0 .and. values <= value)
        if (k == 0) return
        number = low * PACK_MAX + k - 1
        found = values(k)
        if (number + 1 >= c%count) return
        if (k < PACK_MAX) then
            next = values(k + 1)
        else
            call column_range(b, c, low + 1, next, largest, place)
        end if
    end subroutine column_last_not_above

end module fortsearch_columns
