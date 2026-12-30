module fortsearch_short
    !! Blocks of up to 128 terms with few pages each, by rising key: the
    !! distances of the keys, how many pages each term has, then the pages
    !! and impacts of one term after the other. All are packed numbers.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t
    use fortsearch_keys, only: KEY_BYTES, key_number
    use fortsearch_packing, only: pack_numbers, unpack_numbers, skip_numbers, PACK_MAX
    use fortsearch_scoring, only: IMPACT_LEVELS
    implicit none
    private
    public :: short_add, short_write, short_read, short_find

    integer, parameter, public :: LONG_LIST = 2048          ! from so many pages on a term has a list of its own
    integer, parameter :: FULL = 4096                       ! pages of a block
    integer, parameter :: LOW_BITS = 24                     ! of the distance of two keys

    type, public :: short_t
        !! The pages of term t are those from begin(t) + 1 to begin(t + 1).
        integer :: terms = 0
        integer(int64) :: key(PACK_MAX) = 0
        integer(int32) :: begin(PACK_MAX + 1) = 0
        integer(int32), allocatable :: page(:), impact(:)
        logical :: is_full = .false.
    end type short_t

contains

    subroutine short_add(s, key, page, impact)
        !! One more term, with a higher key than those before.
        type(short_t), intent(inout) :: s
        character(len=KEY_BYTES), intent(in) :: key
        integer(int32), intent(in) :: page(:), impact(:)
        integer :: first, last
        if (.not. allocated(s%page)) allocate (s%page(FULL + LONG_LIST), s%impact(FULL + LONG_LIST))
        s%terms = s%terms + 1
        s%key(s%terms) = key_number(key)
        first = s%begin(s%terms) + 1
        last = first + size(page) - 1
        s%page(first:last) = page
        s%impact(first:last) = impact
        s%begin(s%terms + 1) = last
        s%is_full = s%terms == PACK_MAX .or. last >= FULL
    end subroutine short_add

    subroutine short_write(s, a)
        !! The bytes of the block, which is empty afterwards.
        type(short_t), intent(inout) :: s
        type(bytes_t), intent(inout) :: a
        integer(int64) :: distance(PACK_MAX)
        integer(int32) :: number(PACK_MAX), count(PACK_MAX)
        integer :: t, k, n
        n = s%terms
        call pack_first(a, n)
        distance = 0
        distance(1) = s%key(1)
        distance(2:n) = s%key(2:n) - s%key(:n - 1)
        number = int(iand(distance, maskr(LOW_BITS, int64)), int32)
        call pack_numbers(a, number, n)
        number = int(shiftr(distance, LOW_BITS), int32)
        call pack_numbers(a, number, n)
        count = 0
        count(:n) = s%begin(2:n + 1) - s%begin(:n) - 1
        call pack_numbers(a, count, n)
        do t = 1, n
            do k = s%begin(t + 1), s%begin(t) + 2, -1
                s%page(k) = s%page(k) - s%page(k - 1) - 1
            end do
        end do
        call pack_all(a, s%page(:s%begin(n + 1)))
        call pack_all(a, s%impact(:s%begin(n + 1)) - 1)
        s%terms = 0
        s%is_full = .false.
    end subroutine short_write

    subroutine pack_first(a, terms)
        type(bytes_t), intent(inout) :: a
        integer, intent(in) :: terms
        integer(int32) :: number(PACK_MAX)
        number = 0
        number(1) = terms
        call pack_numbers(a, number, 1)
    end subroutine pack_first

    subroutine pack_all(a, values)
        type(bytes_t), intent(inout) :: a
        integer(int32), intent(in) :: values(:)
        integer(int32) :: number(PACK_MAX)
        integer :: k, n
        do k = 1, size(values), PACK_MAX
            n = min(PACK_MAX, size(values) - k + 1)
            number = 0
            number(:n) = values(k:k + n - 1)
            call pack_numbers(a, number, n)
        end do
    end subroutine pack_all

    pure subroutine short_read(b, pages, s, ok)
        !! The block in the bytes `b`, from a file with `pages` pages.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: pages
        type(short_t), intent(inout) :: s
        logical, intent(out) :: ok
        integer(int64) :: place, page
        integer :: t, k, n, all_pages
        call read_terms(b, place, s, ok)
        n = s%terms
        s%terms = 0
        if (.not. ok) return
        all_pages = s%begin(n + 1)
        if (.not. allocated(s%page)) allocate (s%page(FULL + LONG_LIST), s%impact(FULL + LONG_LIST))
        call unpack_part(b, place, all_pages, 1, all_pages, s%page, ok)
        if (ok) call unpack_part(b, place, all_pages, 1, all_pages, s%impact, ok)
        ok = ok .and. all(s%impact(:all_pages) < IMPACT_LEVELS)
        if (.not. ok) return
        s%impact(:all_pages) = s%impact(:all_pages) + 1
        do t = 1, n
            page = -1
            do k = s%begin(t) + 1, s%begin(t + 1)
                page = page + 1 + s%page(k)
                s%page(k) = int(min(page, int(huge(0_int32), int64)), int32)
            end do
            ok = ok .and. page < pages
        end do
        if (ok) s%terms = n
    end subroutine short_read

    pure subroutine short_find(b, pages, key, page, impact, ok)
        !! The pages of one term, none if it is not in the block. The others stay packed.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: pages
        character(len=KEY_BYTES), intent(in) :: key
        integer(int32), allocatable, intent(out) :: page(:), impact(:)
        logical, intent(out) :: ok
        type(short_t) :: s
        integer(int64) :: place, last
        integer :: t, k, n
        call read_terms(b, place, s, ok)
        if (.not. ok) return
        do t = s%terms, 1, -1
            if (s%key(t) == key_number(key)) exit
        end do
        n = 0
        if (t > 0) n = s%begin(t + 1) - s%begin(t)
        allocate (page(n), impact(n))
        if (n == 0) return
        call unpack_part(b, place, s%begin(s%terms + 1), s%begin(t) + 1, s%begin(t + 1), page, ok)
        if (ok) call unpack_part(b, place, s%begin(s%terms + 1), s%begin(t) + 1, s%begin(t + 1), impact, ok)
        ok = ok .and. all(impact < IMPACT_LEVELS)
        if (.not. ok) return
        impact = impact + 1
        last = -1
        do k = 1, n
            last = last + 1 + page(k)
            page(k) = int(min(last, int(huge(0_int32), int64)), int32)
        end do
        ok = last < pages
    end subroutine short_find

    pure subroutine read_terms(b, place, s, ok)
        !! The keys and how many pages each has. The pages are behind `place`.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(out) :: place
        type(short_t), intent(inout) :: s
        logical, intent(out) :: ok
        integer(int32) :: number(PACK_MAX), high(PACK_MAX)
        integer(int64) :: key
        integer :: t, n
        place = 0
        s%terms = 0
        call unpack_numbers(b, place, number, 1, ok)
        n = number(1)
        ok = ok .and. n >= 1 .and. n <= PACK_MAX
        if (ok) call unpack_numbers(b, place, number, n, ok)
        if (ok) call unpack_numbers(b, place, high, n, ok)
        if (.not. ok) return
        key = 0
        do t = 1, n
            key = key + shiftl(int(high(t), int64), LOW_BITS) + number(t)
            s%key(t) = key
        end do
        call unpack_numbers(b, place, number, n, ok)
        if (.not. ok .or. any(number(:n) >= LONG_LIST - 1 .or. number(:n) < 0)) then
            ok = .false.
            return
        end if
        do t = 1, n
            s%begin(t + 1) = s%begin(t) + number(t) + 1
        end do
        ok = s%begin(n + 1) <= FULL + LONG_LIST
        if (ok) s%terms = n
    end subroutine read_terms

    pure subroutine unpack_part(b, place, count, first, last, values, ok)
        !! Numbers `first` to `last` of the `count` behind `place`, which goes behind all of them.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer, intent(in) :: count, first, last
        integer(int32), intent(inout) :: values(:)
        logical, intent(out) :: ok
        integer(int32) :: number(PACK_MAX)
        integer :: k, n, from, to
        ok = .true.
        do k = 1, count, PACK_MAX
            n = min(PACK_MAX, count - k + 1)
            from = max(first, k)
            to = min(last, k + n - 1)
            if (from > to) then
                call skip_numbers(b, place, n, ok)
            else
                call unpack_numbers(b, place, number, n, ok)
                values(from - first + 1:to - first + 1) = number(from - k + 1:to - k + 1)
            end if
            if (.not. ok) return
        end do
    end subroutine unpack_part

end module fortsearch_short
