module fortsearch_cursor
    !! Goes through all terms of an index file by rising key and reads their
    !! pages. The file is read in large pieces, nearly from front to back.
    use iso_fortran_env, only: int8, int32, int64, real64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_bytes, only: text_before
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_t
    use fortsearch_keys, only: KEY_BYTES, key_text
    use fortsearch_layout, only: place_of_block, length_of_block, SECTION_TABLES
    use fortsearch_lists, only: blocks_t, blocks_read, LAYERS, CLASSES
    use fortsearch_postings, only: postings_t, read_pages, BLOCK_MAX
    use fortsearch_short, only: short_t, short_read
    use fortsearch_storage, only: block_reader_t, range_t
    implicit none
    private
    public :: cursor_open, cursor_next, cursor_part, window_read

    integer(int64), parameter :: WINDOW_BYTES = 4194304
    integer, parameter :: SHORT_BLOCKS = 64                    ! read at once

    type, public :: window_t
        !! A piece of the file in memory.
        integer(int8), allocatable :: bytes(:)
        integer(int64) :: first = 0, length = 0
    end type window_t

    type :: run_t
        !! What is left of a layer.
        integer :: block = 0, last = 0                         ! the present block, and the last one
        integer :: next = 1                                    ! posting in the block
        type(postings_t) :: part
        type(window_t) :: pages                                ! if the list is larger than a window
    end type run_t

    type, public :: cursor_t
        type(status_t) :: status
        logical :: is_done = .false.
        character(len=KEY_BYTES) :: key = ''                   ! of the term
        real(real64) :: class_count(0:CLASSES - 1) = 0         ! as in `blocks_t`, 0 for a short list
        integer, private :: from = 0                           ! 1: long lists, 2: short ones
        type(entry_t), private :: long, sparse
        logical, private :: has_long = .false., has_short = .false.
        type(blocks_t), private :: table
        type(run_t), private :: run(LAYERS)
        type(window_t), private :: pages, bytes
        integer(int64), private :: block_end(0:SHORT_BLOCKS) = 0       ! of blocks with short lists in `bytes`
        integer, private :: block = 0, blocks = 0
        type(short_t), private :: short                        ! the present one of them
        integer, private :: next_term = 1, next = 1            ! in it: the term behind the present one, and a page
    end type cursor_t

contains

    subroutine cursor_open(c, index, reader)
        type(cursor_t), intent(out) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        call next_long(c, index)
        call next_short(c, index, reader)
    end subroutine cursor_open

    subroutine fail(c, index)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        if (c%status%ok()) c%status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
        c%is_done = .true.
    end subroutine fail

    subroutine window_read(w, index, reader, place, length, at, status, behind)
        !! `at` is where the bytes from `place` on lie in the window. What lies
        !! `behind` that place is not needed next.
        type(window_t), intent(inout) :: w
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        integer(int64), intent(in) :: place, length
        integer(int64), intent(out) :: at
        type(status_t), intent(inout) :: status
        integer(int64), intent(in), optional :: behind
        type(range_t) :: range(1)
        integer(int64) :: last
        at = place - w%first
        if (at >= 0 .and. at + length <= w%length) return
        at = 0
        if (place < 0 .or. length < 0 .or. place + length > index%blocks_bytes) then
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
            return
        end if
        w%first = place
        last = index%blocks_bytes
        if (present(behind)) last = behind
        w%length = max(length, min(WINDOW_BYTES, last - place))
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
        integer :: l
        if (c%from == 1) call next_long(c, index)
        if (c%from == 2) call next_short(c, index, reader)
        c%from = 0
        if (.not. c%status%ok()) c%is_done = .true.
        if (.not. c%has_long .and. .not. c%has_short) c%is_done = .true.
        if (c%is_done) return
        c%from = 2
        if (c%has_long) then
            c%from = 1
            if (c%has_short) then
                if (text_before(key_text(c%short%key(c%next_term)), c%long%key(:c%long%n))) c%from = 2
            end if
        end if
        c%class_count = 0
        if (c%from == 2) then
            c%key = key_text(c%short%key(c%next_term))
            c%next = c%short%begin(c%next_term) + 1
            c%next_term = c%next_term + 1
            return
        end if
        c%key = c%long%key(:KEY_BYTES)
        tables = index%section(SECTION_TABLES)
        behind = index%section(SECTION_TABLES + 1)
        call blocks_read(index%top, tables + c%long%value, behind, index%pages, c%table, ok)
        if (.not. ok) then
            call fail(c, index)
            return
        end if
        c%class_count = c%table%class_count
        do l = 1, LAYERS
            c%run(l)%block = c%table%begin(l) - 1
            c%run(l)%last = c%table%begin(l + 1) - 1
            c%run(l)%next = 1
            c%run(l)%part%n = 0
            call next_block(c, index, reader, c%run(l))
        end do
    end subroutine cursor_next

    subroutine next_long(c, index)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        call dictionary_next(index%top, index%long, c%long, c%has_long)
        if (.not. c%has_long .and. c%long%number < index%long%count) call fail(c, index)
        if (c%has_long .and. c%long%n /= KEY_BYTES) call fail(c, index)
    end subroutine next_long

    subroutine next_short(c, index, reader)
        !! Unpacks the next block if there is no other term in the present one.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        logical :: ok
        c%has_short = c%next_term <= c%short%terms
        if (c%has_short) return
        if (c%block == c%blocks) then
            call read_short(c, index, reader)
            if (c%blocks == 0 .or. .not. c%status%ok()) return
        end if
        c%block = c%block + 1
        c%next_term = 1
        call short_read(c%bytes%bytes(c%block_end(c%block - 1) + 1:c%block_end(c%block)), index%pages, c%short, ok)
        c%has_short = ok
        if (.not. ok) call fail(c, index)
    end subroutine next_short

    subroutine read_short(c, index, reader)
        !! Several blocks of short lists in one round.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(range_t) :: range(SHORT_BLOCKS)
        integer(int64) :: length, bytes
        logical :: ok
        c%blocks = 0
        c%block = 0
        bytes = 0
        do while (c%blocks < SHORT_BLOCKS)
            call dictionary_next(index%top, index%sparse, c%sparse, ok)
            if (.not. ok) then
                if (c%sparse%number < index%sparse%count) call fail(c, index)
                exit
            end if
            length = length_of_block(c%sparse%value)
            if (place_of_block(c%sparse%value) + length > index%blocks_bytes) call fail(c, index)
            c%blocks = c%blocks + 1
            range(c%blocks) = range_t(index%name, place_of_block(c%sparse%value), length, bytes)
            bytes = bytes + length
            c%block_end(c%blocks) = bytes
        end do
        if (c%blocks == 0 .or. .not. c%status%ok()) return
        if (allocated(c%bytes%bytes)) deallocate (c%bytes%bytes)
        allocate (c%bytes%bytes(bytes))
        call reader%read(range(:c%blocks), c%bytes%bytes, c%status)
    end subroutine read_short

    subroutine cursor_part(c, index, reader, part)
        !! The next pages of the present term by rising number, none behind
        !! the last or if the file is damaged.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(postings_t), intent(inout) :: part
        integer :: last
        part%n = 0
        if (.not. c%status%ok()) return
        if (c%from == 1) then
            call join_layers(c, index, reader, part)
        else
            last = min(c%short%begin(c%next_term), c%next + BLOCK_MAX - 1)
            part%n = last - c%next + 1
            part%page(:part%n) = c%short%page(c%next:last)
            part%impact(:part%n) = c%short%impact(c%next:last)
            c%next = last + 1
        end if
        if (.not. c%status%ok()) part%n = 0
    end subroutine cursor_part

    subroutine join_layers(c, index, reader, part)
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(postings_t), intent(inout) :: part
        integer(int32) :: page
        integer :: l, least
        do while (part%n < BLOCK_MAX .and. c%status%ok())
            least = 0
            page = huge(page)
            do l = 1, LAYERS
                associate (run => c%run(l))
                    if (run%next > run%part%n) cycle
                    if (run%part%page(run%next) >= page) cycle
                    page = run%part%page(run%next)
                    least = l
                end associate
            end do
            if (least == 0) return
            associate (run => c%run(least))
                part%n = part%n + 1
                part%page(part%n) = page
                part%impact(part%n) = run%part%impact(run%next)
                run%next = run%next + 1
                if (run%next > run%part%n) call next_block(c, index, reader, run)
            end associate
        end do
    end subroutine join_layers

    subroutine next_block(c, index, reader, run)
        !! Of a layer, if there is one more.
        type(cursor_t), intent(inout) :: c
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(run_t), intent(inout) :: run
        integer(int64) :: at, behind
        logical :: ok
        run%next = 1
        run%part%n = 0
        if (run%block >= run%last .or. .not. c%status%ok()) return
        run%block = run%block + 1
        associate (t => c%table, k => run%block)
            behind = t%place(t%n) + t%length(t%n)
            if (behind - t%place(1) <= WINDOW_BYTES) then
                call window_read(c%pages, index, reader, t%place(1), behind - t%place(1), at, c%status)
                if (.not. c%status%ok()) return
                at = at + t%place(k) - t%place(1)
                call read_pages(c%pages%bytes, at, t%first(k) - 1, int(t%count(k)), run%part, ok)
            else
                behind = t%place(run%last) + t%length(run%last)
                call window_read(run%pages, index, reader, t%place(k), int(t%length(k), int64), at, c%status, behind)
                if (.not. c%status%ok()) return
                call read_pages(run%pages%bytes, at, t%first(k) - 1, int(t%count(k)), run%part, ok)
            end if
            if (ok) ok = run%part%page(run%part%n) == t%last(k)
        end associate
        if (ok) return
        run%part%n = 0
        call fail(c, index)
    end subroutine next_block

end module fortsearch_cursor
