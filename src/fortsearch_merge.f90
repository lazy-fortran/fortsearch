module fortsearch_merge
    !! One index file from several. The pages keep their order, those that were
    !! removed are left out.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_ARGUMENT
    use fortzip_unzstd, only: zstd_decompress
    use fortzip_inflate, only: ZIP_OK
    use fortsearch_bytes, only: read_number, text_before
    use fortsearch_keys, only: KEY_BYTES
    use fortsearch_columns, only: column_t, column_group
    use fortsearch_cursor
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_t, index_frame, index_pairs, is_removed
    use fortsearch_lists, only: list_writer_t, list_clear, list_expect, list_add
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_postings, only: postings_t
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
        type(list_writer_t) :: list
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
        do f = 1, size(indexes)
            call merge_pages(indexes(f), input(f), out, status)
            if (.not. status%ok()) return
        end do
        do f = 1, size(indexes)
            call merge_texts(indexes(f), reader, out, status)
            if (.not. status%ok()) return
        end do
        call writer_texts_done(out%file)
        do f = 1, size(indexes)
            call merge_pairs(indexes(f), reader, out, status)
            if (.not. status%ok()) return
        end do
        call writer_pairs_done(out%file)
        call merge_terms(indexes, input, reader, out, status)
        if (.not. status%ok()) return
        call writer_finish(out%file)
        status = out%file%status
    end subroutine merge_indexes

    subroutine merge_pages(index, input, out, status)
        !! Time, language and site, which are in the local part.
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
                call writer_page(out%file, time(k), int(language(k)), new_site(site(k)))
            end do
        end do
    end subroutine merge_pages

    subroutine merge_sites(index, new_site, out, ok)
        !! Those with pages that stay. A file may have more sites than pages if
        !! an earlier merge kept the others.
        type(index_t), intent(in) :: index
        integer(int32), allocatable, intent(out) :: new_site(:)
        type(output_t), intent(inout) :: out
        logical, intent(out) :: ok
        type(entry_t) :: entry
        integer(int64) :: site(PACK_MAX), k, page
        logical, allocatable :: is_used(:)
        ok = .true.
        allocate (new_site(0:index%sites%count - 1), source=0_int32)
        allocate (is_used(0:index%sites%count - 1), source=.false.)
        do page = 0, index%pages - 1
            k = mod(page, int(PACK_MAX, int64)) + 1
            if (k == 1) call column_group(index%top, index%site, page / PACK_MAX, site, ok)
            ok = ok .and. site(k) >= 0 .and. site(k) < size(is_used)
            if (.not. ok) return
            if (.not. is_removed(index, page)) is_used(site(k)) = .true.
        end do
        do k = 0, size(new_site) - 1
            call dictionary_next(index%top, index%sites, entry, ok)
            if (.not. ok) return
            if (is_used(k)) call writer_site(out%file, entry%key(:entry%n), new_site(k))
        end do
    end subroutine merge_sites

    subroutine merge_texts(index, reader, out, status)
        !! Frames are copied as they are if all their pages stay and there are not too many.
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
            if (behind - page <= FRAME_PAGES .and. .not. any_removed(index, page, behind)) then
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

    subroutine merge_pairs(index, reader, out, status)
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        type(output_t), intent(inout) :: out
        type(status_t), intent(inout) :: status
        type(window_t) :: window
        integer(int64) :: page, place, length, at
        integer :: level
        logical :: ok
        do page = 0, index%pages - 1
            if (is_removed(index, page)) cycle
            call index_pairs(index, page, place, length, level, ok)
            if (.not. ok) status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
            if (ok) call window_read(window, index, reader, place, length, at, status)
            if (.not. status%ok()) return
            call writer_pairs(out%file, level, window%bytes(at + 1:at + length))
        end do
    end subroutine merge_pairs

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
        type(postings_t) :: part
        character(len=KEY_BYTES) :: key
        integer :: f, least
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
                    if (.not. text_before(input(f)%cursor%key, key)) cycle
                end if
                least = f
                key = input(f)%cursor%key
            end do
            if (least == 0 .or. .not. status%ok() .or. .not. out%file%status%ok()) return
            call list_clear(out%list)
            do f = 1, size(indexes)
                associate (cursor => input(f)%cursor)
                    if (joins(cursor, key)) call list_expect(out%list, cursor%class_count)
                end associate
            end do
            do f = 1, size(indexes)
                associate (cursor => input(f)%cursor)
                    if (.not. joins(cursor, key)) cycle
                    do
                        call cursor_part(cursor, indexes(f), reader, part)
                        if (part%n == 0) exit
                        call add_part(out, part, input(f)%new_page)
                    end do
                    call cursor_next(cursor, indexes(f), reader)
                end associate
            end do
            if (out%list%count > 0) call writer_term(out%file, key, out%list)
            if (.not. out%list%is_good) status = status_fail(STD_ERR_FORMAT, 'the pages of a term are damaged')
        end do
    end subroutine merge_terms

    pure logical function joins(cursor, key)
        type(cursor_t), intent(in) :: cursor
        character(len=KEY_BYTES), intent(in) :: key
        joins = .not. cursor%is_done .and. cursor%key == key
    end function joins

    subroutine add_part(out, part, new_page)
        type(output_t), intent(inout) :: out
        type(postings_t), intent(in) :: part
        integer(int32), intent(in) :: new_page(0:)
        integer(int32) :: page
        integer :: k
        do k = 1, part%n
            page = new_page(part%page(k))
            if (page >= 0) call list_add(out%list, page, part%impact(k))
        end do
    end subroutine add_part

end module fortsearch_merge
