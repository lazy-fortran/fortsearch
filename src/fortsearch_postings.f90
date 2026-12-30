module fortsearch_postings
    !! The pages of a term with its impact in each of them.
    !!
    !! A block of a long list has up to 128 pages in packed numbers. While an
    !! index is built they are plain numbers in memory: the distance from the
    !! page before, then one byte for the impact.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t, add_byte, add_number, read_number
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    use fortsearch_scoring, only: IMPACT_LEVELS
    implicit none
    private
    public :: write_pages, read_pages, add_posting, read_posting

    integer, parameter, public :: BLOCK_MAX = PACK_MAX      ! pages

    type, public :: postings_t
        !! Some pages in which a term occurs, by rising number.
        integer :: n = 0
        integer(int32) :: page(BLOCK_MAX)                   ! from 0
        integer(int32) :: impact(BLOCK_MAX)                 ! level
    end type postings_t

contains

    ! --- blocks ---------------------------------------------------------------

    subroutine write_pages(a, postings, before)
        !! `before` is the last page of the block before, or -1.
        type(bytes_t), intent(inout) :: a
        type(postings_t), intent(in) :: postings
        integer(int32), intent(in) :: before
        integer(int32) :: number(PACK_MAX)
        integer :: n, best
        n = postings%n
        number = 0
        number(1) = postings%page(1) - before - 1
        number(2:n) = postings%page(2:n) - postings%page(1:n - 1) - 1
        call pack_numbers(a, number, n)
        best = maxval(postings%impact(:n))
        number(:n) = best - postings%impact(:n)
        call add_byte(a, best)
        call pack_numbers(a, number, n)
    end subroutine write_pages

    pure subroutine read_pages(b, place, before, n, postings, ok)
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int32), intent(in) :: before
        integer, intent(in) :: n
        type(postings_t), intent(inout) :: postings
        logical, intent(out) :: ok
        integer(int64) :: page
        integer(int32) :: best
        integer :: k
        postings%n = 0
        ok = .false.
        if (place < 0 .or. n < 1) return
        call unpack_numbers(b, place, postings%page, n, ok)
        ok = ok .and. place < size(b, kind=int64)
        if (.not. ok) return
        page = before
        do k = 1, n
            page = page + 1 + postings%page(k)
            postings%page(k) = int(min(page, int(huge(0_int32), int64)), int32)
        end do
        best = iand(int(b(place + 1), int32), 255)
        place = place + 1
        call unpack_numbers(b, place, postings%impact, n, ok)
        if (.not. ok) return
        ok = best <= IMPACT_LEVELS .and. all(postings%impact(:n) < best)        ! they are not negative
        postings%impact(:n) = best - postings%impact(:n)
        if (ok) postings%n = n
    end subroutine read_pages

    ! --- plain numbers ----------------------------------------------------------

    subroutine add_posting(a, page, before, impact)
        type(bytes_t), intent(inout) :: a
        integer(int32), intent(in) :: page, before
        integer, intent(in) :: impact
        call add_number(a, int(page - before - 1, int64))
        call add_byte(a, impact)
    end subroutine add_posting

    pure subroutine read_posting(b, place, before, page, impact, ok)
        !! The page behind the first `place` bytes.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int32), intent(in) :: before
        integer(int32), intent(out) :: page, impact
        logical, intent(out) :: ok
        integer(int64) :: distance
        page = 0
        impact = 0
        call read_number(b, place, distance)
        ok = distance >= 0 .and. distance < huge(0_int32) - max(before, 0) - 1 .and. place < size(b, kind=int64)
        if (.not. ok) return
        page = int(distance + before + 1, int32)
        impact = iand(int(b(place + 1), int32), 255)
        place = place + 1
        ok = impact > 0
    end subroutine read_posting

end module fortsearch_postings
