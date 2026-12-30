module fortsearch_cursor
    !! Goes through all terms of an index file by rising name and reads their
    !! lists. The file is read in large pieces, nearly from front to back.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_bytes, only: read_number
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_t
    use fortsearch_layout, only: place_of_block, length_of_block, SECTION_TABLES
    use fortsearch_lists, only: blocks_t, blocks_read
    use fortsearch_postings, only: block_t, block_reserve, read_pages, read_positions, read_posting
    use fortsearch_scoring, only: BLOCK_MAX
    use fortsearch_storage, only: block_reader_t, range_t
    implicit none
    private
    public :: cursor_open, cursor_next, cursor_block, window_read

    integer(int64), parameter :: WINDOW_BYTES = 4194304
    integer, parameter :: RARE_BLOCKS = 64                     ! read at once

    type, public :: window_t
        !! A piece of the file in memory.
        integer(int8), allocatable :: bytes(:)
        integer(int64) :: first = 0, length = 0
    end type window_t

    type, public :: cursor_t
        type(status_t) :: status
        logical :: is_done = .false.
        character(len=255) :: term = ''
        integer :: n = 0                                       ! bytes of the term
        integer :: blocks = 0                                  ! of the present list. A rare term has one
        integer, private :: from = 0                           ! 1: common terms, 2: rare ones
        type(entry_t), private :: common, sparse
        logical, private :: has_common = .false., has_rare = .false.
        type(blocks_t), private :: table
        type(window_t), private :: pages, positions, rare
        integer(int64), private :: rare_end(0:RARE_BLOCKS) = 0
        integer, private :: rare_block = 0, rare_blocks = 0
        integer(int64), private :: rare_place = 0              ! behind the last record
        integer(int64), private :: record = 0, record_pages = 0
        character(len=255), private :: rare_term = ''
        integer, private :: rare_n = 0
    end type cursor_t

contains

    subroutine cursor_open(c, index, reader)
        type(cursor_t), intent(out) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        call next_common(c, index)
        call next_rare(c, index, reader)
    end subroutine cursor_open

    subroutine fail(c, index)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        if (c%status%ok()) c%status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
        c%is_done = .true.
    end subroutine fail

    subroutine window_read(w, index, reader, place, length, at, status)
        !! `at` is where the bytes from `place` on lie in the window.
        type(window_t), intent(inout) :: w
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer(int64), intent(in) :: place, length
        integer(int64), intent(out) :: at
        type(status_t), intent(inout) :: status
        type(range_t) :: range(1)
        at = place - w%first
        if (at >= 0 .and. at + length <= w%length) return
        at = 0
        if (place < 0 .or. length < 0 .or. place + length > index%blocks_bytes) then
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
            return
        end if
        w%first = place
        w%length = min(max(length, WINDOW_BYTES), index%blocks_bytes - place)
        if (allocated(w%bytes)) then
            if (size(w%bytes, kind=int64) < w%length) deallocate (w%bytes)
        end if
        if (.not. allocated(w%bytes)) allocate (w%bytes(max(w%length, WINDOW_BYTES)))
        range(1) = range_t(index%name, place, w%length, 0_int64)
        call reader%read(range, w%bytes(:w%length), status)
        if (.not. status%ok()) w%length = 0
    end subroutine window_read

    subroutine cursor_next(c, index, reader)
        !! The next term, or is_done.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        logical :: ok
        integer(int64) :: tables, behind
        if (c%from == 1) call next_common(c, index)
        if (c%from == 2) call next_rare(c, index, reader)
        c%from = 0
        if (.not. c%status%ok()) c%is_done = .true.
        if (.not. c%has_common .and. .not. c%has_rare) c%is_done = .true.
        if (c%is_done) return
        c%from = 2
        if (c%has_common) then
            c%from = 1
            if (c%has_rare) then
                if (llt(c%rare_term(:c%rare_n), c%common%key(:c%common%n))) c%from = 2
            end if
        end if
        if (c%from == 2) then
            c%term(:c%rare_n) = c%rare_term(:c%rare_n)
            c%n = c%rare_n
            c%blocks = 1
            return
        end if
        c%term(:c%common%n) = c%common%key(:c%common%n)
        c%n = c%common%n
        tables = index%section(SECTION_TABLES)
        behind = index%section(SECTION_TABLES + 1)
        call blocks_read(index%top, tables + c%common%value, behind, index%pages, c%table, ok)
        if (.not. ok) call fail(c, index)
        c%blocks = c%table%n
    end subroutine cursor_next

    subroutine next_common(c, index)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        call dictionary_next(index%top, index%common, c%common, c%has_common)
        if (.not. c%has_common .and. c%common%number < index%common%count) call fail(c, index)
    end subroutine next_common

    subroutine next_rare(c, index, reader)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer(int64) :: length
        integer :: shared, more, k
        c%has_rare = .false.
        if (c%rare_block > 0) then
            if (c%rare_place >= c%rare_end(c%rare_block)) c%rare_n = 0
        end if
        if (c%rare_place >= c%rare_end(c%rare_blocks)) then
            call read_rare(c, index, reader)
            if (c%rare_blocks == 0 .or. .not. c%status%ok()) return
        end if
        do while (c%rare_place >= c%rare_end(c%rare_block))
            c%rare_block = c%rare_block + 1
        end do
        associate (b => c%rare%bytes, place => c%rare_place)
            if (place + 2 > c%rare_end(c%rare_block)) then
                call fail(c, index)
                return
            end if
            shared = iand(int(b(place + 1)), 255)
            more = iand(int(b(place + 2)), 255)
            place = place + 2
            if (shared > c%rare_n .or. shared + more > len(c%rare_term) .or. place + more > c%rare_end(c%rare_block)) then
                call fail(c, index)
                return
            end if
            do k = 1, more
                c%rare_term(shared + k:shared + k) = char(iand(int(b(place + k)), 255))
            end do
            c%rare_n = shared + more
            place = place + more
            call read_number(b, place, c%record_pages)
            call read_number(b, place, length)
            c%record = place
            if (length < 0 .or. place + length > c%rare_end(c%rare_block) .or. c%record_pages < 1 .or. &
                c%record_pages >= BLOCK_MAX) then
                call fail(c, index)
                return
            end if
            place = place + length
        end associate
        c%has_rare = .true.
    end subroutine next_rare

    subroutine read_rare(c, index, reader)
        !! Several blocks of rare terms in one round.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(range_t) :: range(RARE_BLOCKS)
        integer(int64) :: length, bytes
        logical :: ok
        c%rare_blocks = 0
        c%rare_block = 1
        c%rare_place = 0
        c%rare_n = 0
        bytes = 0
        do while (c%rare_blocks < RARE_BLOCKS)
            call dictionary_next(index%top, index%sparse, c%sparse, ok)
            if (.not. ok) then
                if (c%sparse%number < index%sparse%count) call fail(c, index)
                exit
            end if
            length = length_of_block(c%sparse%value)
            if (place_of_block(c%sparse%value) + length > index%blocks_bytes) call fail(c, index)
            c%rare_blocks = c%rare_blocks + 1
            range(c%rare_blocks) = range_t(index%name, place_of_block(c%sparse%value), length, bytes)
            bytes = bytes + length
            c%rare_end(c%rare_blocks) = bytes
        end do
        if (c%rare_blocks == 0 .or. .not. c%status%ok()) return
        if (allocated(c%rare%bytes)) deallocate (c%rare%bytes)
        allocate (c%rare%bytes(bytes))
        call reader%read(range(:c%rare_blocks), c%rare%bytes, c%status)
    end subroutine read_rare

    subroutine cursor_block(c, index, reader, number, block)
        !! Block `number` of the present term with its positions. It is empty
        !! if the file is damaged.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer, intent(in) :: number
        type(block_t), intent(inout) :: block
        call block_reserve(block)
        block%postings%n = 0
        if (c%status%ok()) call read_block(c, index, reader, number, block)
        if (.not. c%status%ok()) block%postings%n = 0
    end subroutine cursor_block

    subroutine read_block(c, index, reader, number, block)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer, intent(in) :: number
        type(block_t), intent(inout) :: block
        integer(int64) :: at
        integer(int32) :: before
        integer :: n, k
        logical :: ok
        before = -1
        if (c%from == 2) then
            block%first(1) = 1
            block%postings%has = .true.
            at = c%record
            do k = 1, int(c%record_pages)
                call read_posting(c%rare%bytes, at, block, before, ok)
                if (.not. ok) exit
                before = block%postings%page(k)
            end do
            if (.not. ok .or. before >= index%pages) call fail(c, index)
            return
        end if
        associate (t => c%table)
            n = BLOCK_MAX
            if (number == t%n) n = int(t%pages - int(number - 1, int64) * BLOCK_MAX)
            if (number > 1) before = t%last(number - 1)
            call window_read(c%pages, index, reader, t%place(number), int(t%length(number), int64), at, c%status)
            if (.not. c%status%ok()) return
            call read_pages(c%pages%bytes, at, before, n, block%postings, ok)
            if (ok) ok = block%postings%page(n) == t%last(number)
            if (.not. ok) then
                call fail(c, index)
                return
            end if
            call read_some_positions(c, index, reader, t%positions_place(number), t%positions_length(number), block, ok)
        end associate
        if (.not. ok) call fail(c, index)
    end subroutine read_block

    subroutine read_some_positions(c, index, reader, place, length, block, ok)
        !! From the window of the pages if they are there, as for short lists.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer(int64), intent(in) :: place
        integer(int32), intent(in) :: length
        type(block_t), intent(inout) :: block
        logical, intent(out) :: ok
        integer(int64) :: at
        at = place - c%pages%first
        if (at >= 0 .and. at + length <= c%pages%length) then
            call read_positions(c%pages%bytes, at, block, ok)
            return
        end if
        ok = .true.
        call window_read(c%positions, index, reader, place, int(length, int64), at, c%status)
        if (c%status%ok()) call read_positions(c%positions%bytes, at, block, ok)
    end subroutine read_some_positions

end module fortsearch_cursor
