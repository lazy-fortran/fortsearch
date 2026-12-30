module fortsearch_packing
    !! Up to 128 numbers in as few bits as most of them need. The larger ones
    !! follow behind: "patched frame of reference", Zukowski et al., ICDE 2006.
    !!
    !! Bytes: width, number of large ones, the low bits of all, then place and
    !! high bits of each large one. The low bits lie in four columns of 32-bit
    !! words, number k in column mod(k, 4), so that four are read at once.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t, reserve, add_number, read_number
    implicit none
    private
    public :: pack_numbers, unpack_numbers, skip_numbers

    integer, parameter, public :: PACK_MAX = 128
    integer, parameter :: COLUMNS = 4, ROWS = PACK_MAX / COLUMNS

contains

    subroutine pack_numbers(a, values, n)
        !! Adds values(1:n), which are not negative, to the bytes.
        type(bytes_t), intent(inout) :: a
        integer(int32), intent(in) :: values(PACK_MAX)
        integer, intent(in) :: n
        integer(int32) :: words(0:COLUMNS * ROWS - 1), low
        integer :: width, large, k, row, column, word, shift, used
        call choose_width(values, n, width, large)
        words = 0
        do k = 0, n - 1
            low = values(k + 1)
            if (width < 31) low = iand(low, shiftl(1, width) - 1)
            row = k / COLUMNS
            column = iand(k, COLUMNS - 1)
            word = COLUMNS * (row * width / 32) + column
            shift = iand(row * width, 31)
            words(word) = ior(words(word), shiftl(low, shift))
            if (shift + width > 32) words(word + COLUMNS) = ior(words(word + COLUMNS), shiftr(low, 32 - shift))
        end do
        used = words_used(n, width)
        call reserve(a, 2 + 4_int64 * used)
        a%b(a%n + 1) = int(width, int8)
        a%b(a%n + 2) = int(large, int8)
        if (used > 0) a%b(a%n + 3:a%n + 2 + 4 * used) = transfer(words(0:used - 1), 0_int8, 4 * used)
        a%n = a%n + 2 + 4 * used
        if (large == 0) return
        do k = 1, n
            if (shiftr(values(k), width) == 0) cycle
            call reserve(a, 1_int64)
            a%n = a%n + 1
            a%b(a%n) = int(k - 1, int8)
            call add_number(a, int(shiftr(values(k), width), int64))
        end do
    end subroutine pack_numbers

    pure integer function words_used(n, width)
        integer, intent(in) :: n, width
        words_used = COLUMNS * ((((n + COLUMNS - 1) / COLUMNS) * width + 31) / 32)
    end function words_used

    pure subroutine choose_width(values, n, width, large)
        !! The width with the fewest bytes.
        integer(int32), intent(in) :: values(PACK_MAX)
        integer, intent(in) :: n
        integer, intent(out) :: width, large
        integer :: with_length(0:31), k, w, cost, best, above
        with_length = 0
        do k = 1, n
            w = 32 - leadz(values(k))
            with_length(w) = with_length(w) + 1
        end do
        width = 31
        large = 0
        best = huge(best)
        do w = 0, 31
            cost = 4 * words_used(n, w)
            above = 0
            do k = w + 1, 31
                cost = cost + with_length(k) * (1 + (k - w + 6) / 7)
                above = above + with_length(k)
            end do
            if (cost < best .and. above < PACK_MAX) then
                best = cost
                width = w
                large = above
            end if
        end do
    end subroutine choose_width

    pure subroutine unpack_numbers(b, place, values, n, ok)
        !! The `n` numbers behind the first `place` bytes, which grows by their
        !! length. Elements of `values` behind them may change. `ok` is false
        !! if the bytes cannot be such numbers.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int32), intent(inout) :: values(PACK_MAX)
        integer, intent(in) :: n
        logical, intent(out) :: ok
        integer(int32) :: words(0:PACK_MAX + COLUMNS - 1)
        integer :: width, large, used, k, at
        integer(int64) :: high
        ok = .false.
        if (n < 0 .or. n > PACK_MAX .or. place < 0 .or. place + 2 > size(b, kind=int64)) return
        width = b(place + 1)
        large = b(place + 2)
        if (width < 0 .or. width > 31 .or. large < 0) return
        used = words_used(n, width)
        if (place + 2 + 4 * used > size(b, kind=int64)) return
        if (width == 0) then
            values = 0
        else
            words(0:used - 1) = transfer(b(place + 3:place + 2 + 4 * used), 0_int32, used)
            words(used:used + COLUMNS - 1) = 0
            call spread_words(words, width, (n + COLUMNS - 1) / COLUMNS, values)
        end if
        place = place + 2 + 4 * used
        do k = 1, large
            if (place >= size(b, kind=int64)) return
            place = place + 1
            at = b(place) + 1
            if (at < 1 .or. at > n) return
            call read_number(b, place, high)
            if (high < 0 .or. high > shiftr(huge(0_int32), width)) return
            values(at) = ior(values(at), int(shiftl(high, width), int32))
        end do
        ok = .true.
    end subroutine unpack_numbers

    pure subroutine skip_numbers(b, place, n, ok)
        !! Goes behind `n` numbers without a look at them.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer, intent(in) :: n
        logical, intent(out) :: ok
        integer :: width, large, k
        integer(int64) :: high
        ok = .false.
        if (place < 0 .or. place + 2 > size(b, kind=int64)) return
        width = b(place + 1)
        large = b(place + 2)
        if (width < 0 .or. width > 31 .or. large < 0) return
        place = place + 2 + 4 * words_used(n, width)
        do k = 1, large
            place = place + 1
            if (place >= size(b, kind=int64)) return
            call read_number(b, place, high)
            if (high < 0) return
        end do
        ok = place <= size(b, kind=int64)
    end subroutine skip_numbers

    pure subroutine spread_words(words, width, used_rows, values)
        integer(int32), intent(in) :: words(0:COLUMNS - 1, 0:ROWS)
        integer, intent(in) :: width, used_rows
        integer(int32), intent(inout) :: values(0:COLUMNS - 1, 0:ROWS - 1)
        integer(int32) :: mask
        integer :: row, column, word, shift
        mask = shiftr(-1_int32, 32 - width)
        do row = 0, used_rows - 1
            word = shiftr(row * width, 5)
            shift = iand(row * width, 31)
            if (shift + width <= 32) then
                do column = 0, COLUMNS - 1
                    values(column, row) = iand(shiftr(words(column, word), shift), mask)
                end do
            else
                do column = 0, COLUMNS - 1
                    values(column, row) = iand(ior(shiftr(words(column, word), shift), &
                        shiftl(words(column, word + 1), 32 - shift)), mask)
                end do
            end if
        end do
    end subroutine spread_words

end module fortsearch_packing
