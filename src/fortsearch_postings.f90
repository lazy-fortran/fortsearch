module fortsearch_postings
    !! The pages of a term, how often it occurs in their fields, and where.
    !!
    !! A term in fewer than 128 pages has one record: number of pages, then for
    !! each page its distance from the one before, the levels of the four
    !! fields, and the positions.
    !!
    !! Other terms have blocks of 128 pages, and a block of positions for each.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t, add_byte, add_number, read_number
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    use fortsearch_scoring, only: postings_t, FIELDS, BODY, LEVELS, BLOCK_MAX
    implicit none
    private
    public :: write_pages, read_pages, write_positions, read_positions, add_posting, read_posting, block_reserve

    integer, parameter, public :: POSITIONS_MAX = 400       ! of a term in a page. Later ones are left out
    integer, parameter :: EXACT = 7                         ! levels up to this one are the frequency itself

    type, public :: block_t
        type(postings_t) :: postings
        integer :: first(BLOCK_MAX + 1) = 1                 ! where the positions of a page begin
        integer(int32), allocatable :: position(:)
    end type block_t

contains

    subroutine block_reserve(block)
        type(block_t), intent(inout) :: block
        if (.not. allocated(block%position)) allocate (block%position(BLOCK_MAX * POSITIONS_MAX))
    end subroutine block_reserve

    elemental integer(int32) function swapped(level)
        !! One occurrence in the text is the most frequent case and gets the 0.
        integer(int32), intent(in) :: level
        swapped = level
        if (level < 2) swapped = 1 - level
    end function swapped

    ! --- blocks ---------------------------------------------------------------

    subroutine write_pages(a, postings, before)
        !! `before` is the last page of the block before, or -1.
        type(bytes_t), intent(inout) :: a
        type(postings_t), intent(in) :: postings
        integer(int32), intent(in) :: before
        integer(int32) :: distance(PACK_MAX)
        integer :: f, n, flags
        n = postings%n
        distance = 0
        distance(1) = postings%page(1) - before - 1
        distance(2:n) = postings%page(2:n) - postings%page(1:n - 1) - 1
        flags = 0
        do f = 1, FIELDS
            if (postings%has(f)) flags = ibset(flags, f - 1)
        end do
        call add_byte(a, flags)
        call pack_numbers(a, distance, n)
        do f = 1, FIELDS
            if (.not. postings%has(f)) cycle
            if (f == BODY) then
                call pack_numbers(a, swapped(postings%level(:, f)), n)
            else
                call pack_numbers(a, postings%level(:, f), n)
            end if
        end do
    end subroutine write_pages

    pure subroutine read_pages(b, place, before, n, postings, ok)
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int32), intent(in) :: before
        integer, intent(in) :: n
        type(postings_t), intent(inout) :: postings
        logical, intent(out) :: ok
        integer(int64) :: page
        integer :: f, flags, k
        postings%n = 0
        ok = .false.
        if (place < 0 .or. place >= size(b, kind=int64) .or. n < 1) return
        flags = b(place + 1)
        place = place + 1
        call unpack_numbers(b, place, postings%page, n, ok)
        if (.not. ok) return
        page = before
        do k = 1, n
            page = page + 1 + postings%page(k)
            postings%page(k) = int(min(page, int(huge(0_int32), int64)), int32)
        end do
        do f = 1, FIELDS
            postings%has(f) = btest(flags, f - 1)
            if (.not. postings%has(f)) cycle
            call unpack_numbers(b, place, postings%level(:, f), n, ok)
            if (.not. ok) return
            if (f == BODY) postings%level(:n, f) = swapped(postings%level(:n, f))
            if (any(postings%level(:n, f) > 15)) ok = .false.
            if (.not. ok) return
        end do
        postings%n = n
    end subroutine read_pages

    pure integer function expected(postings, k)
        !! Number of positions of the k-th page by its levels.
        type(postings_t), intent(in) :: postings
        integer, intent(in) :: k
        integer :: f
        expected = 0
        do f = 1, FIELDS
            if (postings%has(f)) expected = expected + LEVELS(postings%level(k, f))
        end do
    end function expected

    pure logical function is_rounded(postings, k)
        type(postings_t), intent(in) :: postings
        integer, intent(in) :: k
        integer :: f
        is_rounded = .false.
        do f = 1, FIELDS
            if (postings%has(f)) is_rounded = is_rounded .or. postings%level(k, f) > EXACT
        end do
    end function is_rounded

    subroutine write_positions(a, block)
        !! How many positions a page has beyond those by its levels, where these
        !! were rounded, then the distances of the positions.
        type(bytes_t), intent(inout) :: a
        type(block_t), intent(in) :: block
        integer(int32) :: distance(PACK_MAX)
        integer :: k, j, n, before
        do k = 1, block%postings%n
            if (is_rounded(block%postings, k)) call add_number(a, &
                int(block%first(k + 1) - block%first(k) - expected(block%postings, k), int64))
        end do
        n = 0
        distance = 0
        do k = 1, block%postings%n
            before = -1
            do j = block%first(k), block%first(k + 1) - 1
                n = n + 1
                distance(n) = block%position(j) - before - 1
                before = block%position(j)
                if (n < PACK_MAX) cycle
                call pack_numbers(a, distance, n)
                n = 0
            end do
        end do
        if (n > 0) call pack_numbers(a, distance, n)
    end subroutine write_positions

    pure subroutine read_positions(b, place, block, ok)
        !! For a block with its pages.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        type(block_t), intent(inout) :: block
        logical, intent(out) :: ok
        integer(int32) :: distance(PACK_MAX)
        integer(int64) :: more, position
        integer :: k, j, n, total, done
        ok = .false.
        block%first(1) = 1
        do k = 1, block%postings%n
            more = 0
            if (is_rounded(block%postings, k)) call read_number(b, place, more)
            more = more + expected(block%postings, k)
            if (more < 0 .or. more > POSITIONS_MAX) return
            block%first(k + 1) = block%first(k) + int(more)
        end do
        total = block%first(block%postings%n + 1) - 1
        do done = 0, total - 1, PACK_MAX
            n = min(PACK_MAX, total - done)
            call unpack_numbers(b, place, distance, n, ok)
            if (.not. ok) return
            block%position(done + 1:done + n) = distance(:n)
        end do
        do k = 1, block%postings%n
            position = -1
            do j = block%first(k), block%first(k + 1) - 1
                position = min(position + 1 + block%position(j), int(huge(0_int32) - 1, int64))
                block%position(j) = int(position, int32)
            end do
        end do
        ok = .true.
    end subroutine read_positions

    ! --- records of rare terms ------------------------------------------------

    pure integer function joined_levels(level)
        integer(int32), intent(in) :: level(FIELDS)
        joined_levels = swapped(level(BODY)) + 16 * level(1) + 256 * level(2) + 4096 * level(4)
    end function joined_levels

    subroutine add_posting(a, page, before, level, positions)
        type(bytes_t), intent(inout) :: a
        integer(int32), intent(in) :: page, before
        integer(int32), intent(in) :: level(FIELDS), positions(:)
        integer(int32) :: last
        integer :: k
        call add_number(a, int(page - before - 1, int64))
        call add_number(a, int(joined_levels(level), int64))
        if (any(level > EXACT)) call add_number(a, int(size(positions) - sum(LEVELS(level)), int64))
        last = -1
        do k = 1, size(positions)
            call add_number(a, int(positions(k) - last - 1, int64))
            last = positions(k)
        end do
    end subroutine add_posting

    pure subroutine read_posting(b, place, block, before, ok)
        !! Adds the page behind the first `place` bytes to the block.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        type(block_t), intent(inout) :: block
        integer(int32), intent(in) :: before
        logical, intent(out) :: ok
        integer(int64) :: distance, joined, more, position
        integer(int32) :: level(FIELDS)
        integer :: k, n, first
        ok = .false.
        if (block%postings%n == BLOCK_MAX) return
        call read_number(b, place, distance)
        call read_number(b, place, joined)
        if (distance < 0 .or. joined < 0 .or. joined > 65535) return
        level = int([iand(shiftr(joined, 4), 15_int64), iand(shiftr(joined, 8), 15_int64), &
            iand(joined, 15_int64), shiftr(joined, 12)], int32)
        level(BODY) = swapped(level(BODY))
        more = 0
        if (any(level > EXACT)) call read_number(b, place, more)
        more = more + sum(LEVELS(level))
        distance = distance + before + 1
        if (more < 0 .or. more > POSITIONS_MAX .or. distance >= huge(0_int32)) return
        n = block%postings%n + 1
        block%postings%page(n) = int(distance, int32)
        block%postings%level(n, :) = level
        first = block%first(n)
        position = -1
        do k = first, first + int(more) - 1
            call read_number(b, place, distance)
            if (distance < 0) return
            position = min(position + 1 + distance, int(huge(0_int32) - 1, int64))
            block%position(k) = int(position, int32)
        end do
        block%first(n + 1) = first + int(more)
        block%postings%n = n
        ok = .true.
    end subroutine read_posting

end module fortsearch_postings
