module fortsearch_lists
    !! The list of a term in many pages. In the part of the file that stays
    !! local: number of pages, place of the first block, and for each block its
    !! last page, its length, that of its positions and its largest impact.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortsearch_bytes, only: bytes_t, add_bytes, add_number, read_number
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    use fortsearch_postings, only: block_t, write_pages, write_positions
    use fortsearch_scoring, only: scorer_t, block_impacts, impact_byte, BLOCK_MAX, FIELDS, IMPACT_LEVELS
    implicit none
    private
    public :: list_clear, list_add_block, list_finish, blocks_read

    type, public :: list_writer_t
        type(bytes_t) :: pages, positions, table
        integer(int32) :: last = -1
        integer(int64) :: count = 0                         ! pages
        integer :: waiting = 0                              ! blocks not in the table yet
        integer(int32) :: row(PACK_MAX, 4) = 0
    end type list_writer_t

    type, public :: blocks_t
        !! The blocks of a list, read from the table.
        integer(int64) :: pages = 0
        integer :: n = 0
        integer(int32), allocatable :: last(:), length(:), positions_length(:), best(:)
        integer(int64), allocatable :: place(:), positions_place(:)
    end type blocks_t

contains

    subroutine list_clear(w)
        type(list_writer_t), intent(inout) :: w
        w%pages%n = 0
        w%positions%n = 0
        w%table%n = 0
        w%last = -1
        w%count = 0
        w%waiting = 0
    end subroutine list_clear

    subroutine list_add_block(w, block, scorer, lengths)
        !! 128 pages, in the last block fewer. `block%postings%has` is set here.
        type(list_writer_t), intent(inout) :: w
        type(block_t), intent(inout) :: block
        type(scorer_t), intent(in) :: scorer
        integer(int8), intent(in), contiguous :: lengths(0:, :)
        real(real32) :: impact(BLOCK_MAX)
        integer(int64) :: before, positions_before
        integer(int32) :: last
        integer :: f, n
        n = block%postings%n
        do f = 1, FIELDS
            block%postings%has(f) = any(block%postings%level(:n, f) > 0)
        end do
        call block_impacts(scorer, lengths, block%postings, impact)
        before = w%pages%n
        positions_before = w%positions%n
        call write_pages(w%pages, block%postings, w%last)
        call write_positions(w%positions, block)
        last = block%postings%page(n)
        w%waiting = w%waiting + 1
        w%row(w%waiting, 1) = last - w%last - n
        w%row(w%waiting, 2) = int(w%pages%n - before, int32)
        w%row(w%waiting, 3) = int(w%positions%n - positions_before, int32)
        w%row(w%waiting, 4) = IMPACT_LEVELS - impact_byte(maxval(impact(:n)))
        w%last = last
        w%count = w%count + n
        if (w%waiting == PACK_MAX) call write_rows(w)
    end subroutine list_add_block

    subroutine write_rows(w)
        type(list_writer_t), intent(inout) :: w
        integer :: k
        do k = 1, 4
            call pack_numbers(w%table, w%row(:, k), w%waiting)
        end do
        w%waiting = 0
    end subroutine write_rows

    subroutine list_finish(w, place, a)
        !! Adds what stays local to `a`. The caller writes `w%pages` to `place`
        !! in the file and `w%positions` behind it.
        type(list_writer_t), intent(inout) :: w
        integer(int64), intent(in) :: place
        type(bytes_t), intent(inout) :: a
        if (w%waiting > 0) call write_rows(w)
        call add_number(a, w%count)
        call add_number(a, place)
        call add_number(a, w%pages%n)
        call add_bytes(a, w%table%b(:w%table%n))
    end subroutine list_finish

    subroutine blocks_read(b, first, last, pages, blocks, ok)
        !! The table in the bytes first + 1 to last of a file with `pages` pages.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: first, last, pages
        type(blocks_t), intent(inout) :: blocks
        logical, intent(out) :: ok
        integer(int32) :: row(PACK_MAX, 4)
        integer(int64) :: place, next, next_positions, page
        integer :: k, j, n, r
        ok = .false.
        place = first
        if (first < 0 .or. last > size(b, kind=int64)) return
        call read_number(b(:last), place, blocks%pages)
        call read_number(b(:last), place, next)
        call read_number(b(:last), place, next_positions)
        if (blocks%pages < 1 .or. blocks%pages > pages .or. next < 0 .or. next_positions < 0) return
        next_positions = next + next_positions
        n = int((blocks%pages + BLOCK_MAX - 1) / BLOCK_MAX)
        ! Each group of rows has at least 8 bytes.
        if (int(n, int64) > (last - place) * PACK_MAX) return
        call make_room(blocks, n)
        page = -1
        do k = 0, n - 1, PACK_MAX
            r = min(PACK_MAX, n - k)
            do j = 1, 4
                call unpack_numbers(b(:last), place, row(:, j), r, ok)
                if (.not. ok) return
            end do
            do j = 1, r
                page = page + row(j, 1) + BLOCK_MAX
                if (k + j == n) page = page - BLOCK_MAX + blocks%pages - int(n - 1, int64) * BLOCK_MAX
                ok = page < pages .and. row(j, 4) <= IMPACT_LEVELS
                if (.not. ok) return
                blocks%last(k + j) = int(page, int32)
                blocks%place(k + j) = next
                blocks%length(k + j) = row(j, 2)
                blocks%positions_place(k + j) = next_positions
                blocks%positions_length(k + j) = row(j, 3)
                blocks%best(k + j) = IMPACT_LEVELS - row(j, 4)
                next = next + row(j, 2)
                next_positions = next_positions + row(j, 3)
            end do
        end do
        ok = .true.
    end subroutine blocks_read

    subroutine make_room(blocks, n)
        type(blocks_t), intent(inout) :: blocks
        integer, intent(in) :: n
        blocks%n = n
        if (allocated(blocks%last)) then
            if (size(blocks%last) >= n) return
            deallocate (blocks%last, blocks%length, blocks%positions_length, blocks%best, blocks%place, blocks%positions_place)
        end if
        allocate (blocks%last(n), blocks%length(n), blocks%positions_length(n), blocks%best(n), blocks%place(n), &
            blocks%positions_place(n))
    end subroutine make_room

end module fortsearch_lists
