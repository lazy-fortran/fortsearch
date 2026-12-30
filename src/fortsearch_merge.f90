module fortsearch_merge
    !! One index file from several. The pages keep their order, those that were
    !! removed are left out.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_ARGUMENT
    use fortzip_unzstd, only: zstd_decompress
    use fortzip_inflate, only: ZIP_OK
    use fortsearch_bytes, only: bytes_t, read_number
    use fortsearch_columns, only: column_t, column_group
    use fortsearch_cursor
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_t, index_frame, is_removed
    use fortsearch_lists, only: list_writer_t, list_clear, list_add_block
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_postings, only: block_t, block_reserve, add_posting
    use fortsearch_scoring, only: scorer_t, make_scorer, FIELDS, BLOCK_MAX
    use fortsearch_storage, only: block_reader_t, byte_sink_t
    use fortsearch_writer
    implicit none
    private
    public :: merge_indexes

    type :: input_t
        integer(int32), allocatable :: new_page(:)           ! -1 for removed ones, from 0
        type(cursor_t) :: cursor
    end type input_t

    type :: output_t
        type(index_writer_t) :: file
        type(scorer_t) :: scorer
        integer(int8), allocatable :: lengths(:, :)
        type(list_writer_t) :: list
        type(block_t) :: block                               ! pages not written yet
        type(bytes_t) :: record
        logical :: is_list = .false.                         ! there were 128 pages of the term already
    end type output_t

contains

    subroutine merge_indexes(indexes, reader, sink, status)
        type(index_t), intent(in) :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        class(byte_sink_t), intent(in), target :: sink
        type(status_t), intent(out) :: status
        type(input_t), allocatable :: input(:)
        type(output_t), allocatable :: out
        integer :: f
        if (sum(indexes%pages) >= huge(0_int32)) then
            status = status_fail(STD_ERR_ARGUMENT, 'too many pages for one index file')
            return
        end if
        allocate (input(size(indexes)), out)
        call writer_open(out%file, sink)
        call make_scorer(out%scorer)
        call block_reserve(out%block)
        do f = 1, size(indexes)
            call merge_pages(indexes(f), input(f), out, status)
            if (.not. status%ok()) return
        end do
        do f = 1, size(indexes)
            call merge_texts(indexes(f), reader, out, status)
            if (.not. status%ok()) return
        end do
        call writer_texts_done(out%file)
        call merge_terms(indexes, input, reader, out, status)
        if (.not. status%ok()) return
        call writer_finish(out%file)
        status = out%file%status
    end subroutine merge_indexes

    subroutine merge_pages(index, input, out, status)
        !! Lengths, time, language and site, which are in the local part.
        type(index_t), intent(in) :: index
        type(input_t), intent(inout) :: input
        type(output_t), intent(inout) :: out
        type(status_t), intent(out) :: status
        integer(int64), dimension(PACK_MAX) :: time, language, site
        integer(int32), allocatable :: new_site(:)
        integer(int64) :: g, page
        integer :: k
        logical :: ok(3)
        call merge_sites(index, new_site, out, ok(1))
        if (.not. ok(1)) then
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
            return
        end if
        allocate (input%new_page(0:max(index%pages, 1_int64) - 1), source=-1_int32)
        do g = 0, index%time%groups - 1
            call column_group(index%top, index%time, g, time, ok(1))
            call column_group(index%top, index%language, g, language, ok(2))
            call column_group(index%top, index%site, g, site, ok(3))
            do k = 1, int(min(int(PACK_MAX, int64), index%pages - g * PACK_MAX))
                if (site(k) < 0 .or. site(k) >= size(new_site) .or. language(k) > 676) ok(1) = .false.
                if (.not. all(ok)) then
                    status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
                    return
                end if
                page = g * PACK_MAX + k - 1
                if (is_removed(index, page)) cycle
                input%new_page(page) = int(out%file%pages, int32)
                call writer_page(out%file, iand(int(index%lengths(page, :)), 255), time(k), int(language(k)), &
                    new_site(site(k)))
            end do
        end do
    end subroutine merge_pages

    subroutine merge_sites(index, new_site, out, ok)
        type(index_t), intent(in) :: index
        integer(int32), allocatable, intent(out) :: new_site(:)
        type(output_t), intent(inout) :: out
        logical, intent(out) :: ok
        type(entry_t) :: entry
        integer(int64) :: k
        ok = .true.
        allocate (new_site(0:min(index%sites%count, index%pages) - 1), source=0_int32)
        do k = 0, size(new_site) - 1
            call dictionary_next(index%top, index%sites, entry, ok)
            if (.not. ok) return
            call writer_site(out%file, entry%key(:entry%n), new_site(k))
        end do
    end subroutine merge_sites

    subroutine merge_texts(index, reader, out, status)
        !! Frames are copied as they are if all their pages stay.
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(output_t), intent(inout) :: out
        type(status_t), intent(inout) :: status
        type(window_t) :: window
        integer(int8), allocatable :: texts(:)
        integer(int64) :: page, behind, place, length, first, at, p, n
        integer :: result
        logical :: ok
        page = 0
        do while (page < index%pages)
            call index_frame(index, page, place, length, first, behind, ok)
            if (ok) call window_read(window, index, reader, place, length, at, status)
            if (.not. ok .or. .not. status%ok()) exit
            behind = min(behind, index%pages)
            if (.not. any_removed(index, page, behind)) then
                call writer_frame(out%file, window%bytes(at + 1:at + length), behind - page)
            else
                call zstd_decompress(window%bytes(at + 1:at + length), texts, result)
                ok = result == ZIP_OK
                if (.not. ok) exit
                at = 0
                do p = page, behind - 1
                    call read_number(texts, at, n)
                    ok = n >= 0 .and. n <= size(texts, kind=int64) - at
                    if (.not. ok) exit
                    if (.not. is_removed(index, p)) call writer_text(out%file, texts(at + 1:at + n))
                    at = at + n
                end do
            end if
            if (.not. ok) exit
            page = behind
        end do
        if (status%ok() .and. page < index%pages) &
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
    end subroutine merge_texts

    pure logical function any_removed(index, first, behind)
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: first, behind
        integer(int64) :: p
        any_removed = .false.
        if (.not. allocated(index%removed)) return
        do p = first, behind - 1
            any_removed = any_removed .or. is_removed(index, p)
        end do
    end function any_removed

    ! --- terms --------------------------------------------------------------------

    subroutine merge_terms(indexes, input, reader, out, status)
        type(index_t), intent(in) :: indexes(:)
        type(input_t), intent(inout) :: input(:)
        class(block_reader_t), intent(inout) :: reader
        type(output_t), intent(inout) :: out
        type(status_t), intent(inout) :: status
        type(block_t) :: block
        character(len=255) :: term
        integer :: f, k, n, least
        logical :: takes_part
        allocate (out%lengths(0:max(out%file%pages, 1_int64) - 1, FIELDS))
        do f = 1, FIELDS
            if (out%file%pages > 0) out%lengths(:, f) = out%file%lengths(f)%b(:out%file%pages)
        end do
        do f = 1, size(indexes)
            call cursor_open(input(f)%cursor, indexes(f), reader)
            call cursor_next(input(f)%cursor, indexes(f), reader)
        end do
        do
            least = 0
            do f = 1, size(indexes)
                if (.not. input(f)%cursor%status%ok()) status = input(f)%cursor%status
                if (input(f)%cursor%is_done) cycle
                if (least > 0) then
                    if (.not. llt(input(f)%cursor%term(:input(f)%cursor%n), term(:n))) cycle
                end if
                least = f
                n = input(f)%cursor%n
                term(:n) = input(f)%cursor%term(:n)
            end do
            if (least == 0 .or. .not. status%ok() .or. .not. out%file%status%ok()) return
            call begin_term(out)
            do f = 1, size(indexes)
                associate (cursor => input(f)%cursor)
                    takes_part = .not. cursor%is_done .and. cursor%n == n
                    if (takes_part) takes_part = cursor%term(:n) == term(:n)
                    if (.not. takes_part) cycle
                    do k = 1, cursor%blocks
                        call cursor_block(cursor, indexes(f), reader, k, block)
                        call add_block(out, block, input(f)%new_page)
                    end do
                    call cursor_next(cursor, indexes(f), reader)
                end associate
            end do
            call end_term(out, term(:n))
        end do
    end subroutine merge_terms

    subroutine begin_term(out)
        type(output_t), intent(inout) :: out
        out%is_list = .false.
        call list_clear(out%list)
        out%block%postings%n = 0
        out%block%first(1) = 1
    end subroutine begin_term

    subroutine add_block(out, block, new_page)
        type(output_t), intent(inout) :: out
        type(block_t), intent(in) :: block
        integer(int32), intent(in) :: new_page(0:)
        integer(int32) :: page
        integer :: k, n, f, first, count
        do k = 1, block%postings%n
            page = new_page(block%postings%page(k))
            if (page < 0) cycle
            n = out%block%postings%n + 1
            first = out%block%first(n)
            count = block%first(k + 1) - block%first(k)
            out%block%postings%page(n) = page
            do f = 1, FIELDS
                out%block%postings%level(n, f) = merge(block%postings%level(k, f), 0, block%postings%has(f))
            end do
            out%block%position(first:first + count - 1) = block%position(block%first(k):block%first(k + 1) - 1)
            out%block%first(n + 1) = first + count
            out%block%postings%n = n
            if (n == BLOCK_MAX) call write_block(out)
        end do
    end subroutine add_block

    subroutine write_block(out)
        type(output_t), intent(inout) :: out
        out%is_list = .true.
        call list_add_block(out%list, out%block, out%scorer, out%lengths)
        out%block%postings%n = 0
    end subroutine write_block

    subroutine end_term(out, term)
        type(output_t), intent(inout) :: out
        character(len=*), intent(in) :: term
        integer(int32) :: before, level(FIELDS)
        integer :: k
        associate (block => out%block)
            if (out%is_list) then
                if (block%postings%n > 0) call write_block(out)
                call writer_list(out%file, term, out%list)
            else if (block%postings%n > 0) then
                before = -1
                out%record%n = 0
                do k = 1, block%postings%n
                    level = block%postings%level(k, :)
                    call add_posting(out%record, block%postings%page(k), before, level, &
                        block%position(block%first(k):block%first(k + 1) - 1))
                    before = block%postings%page(k)
                end do
                call writer_rare(out%file, term, int(block%postings%n, int32), out%record%b(:out%record%n))
            end if
        end associate
    end subroutine end_term

end module fortsearch_merge
