module fortsearch_writer
    !! Writes an index file from its first to its last byte: pages with their
    !! texts, then terms by rising name. What stays local comes last.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t
    use fortzip_zstd, only: zstd_compress_into, zstd_bound, zstd_write_work_t
    use fortsearch_bytes, only: bytes_t, reserve, add_byte, add_bytes, add_text, add_number, add_long
    use fortsearch_columns, only: column_writer_t, column_add, column_finish
    use fortsearch_dictionary, only: dictionary_writer_t, dictionary_add, dictionary_finish
    use fortsearch_hash, only: texts_t, texts_clear, number_of, text_of
    use fortsearch_layout
    use fortsearch_lists, only: list_writer_t, list_finish
    use fortsearch_scoring, only: FIELDS
    use fortsearch_sorting, only: sort_texts
    use fortsearch_storage, only: byte_sink_t
    implicit none
    private
    public :: writer_open, writer_site, writer_page, writer_text, writer_frame, writer_texts_done, &
        writer_rare, writer_list, writer_finish

    integer, parameter :: FRAME_BYTES = 16384         ! of texts, compressed together
    integer, parameter :: RARE_BYTES = 4096
    integer, parameter :: LEVEL = 3
    integer(int64), parameter :: HELD_BYTES = 4194304

    type, public :: index_writer_t
        type(status_t) :: status                       ! of the first fault. Later calls do nothing
        integer(int64) :: pages = 0
        integer(int64) :: written = 0
        type(bytes_t) :: lengths(FIELDS)
        type(texts_t), private :: sites
        integer(int32), allocatable, private :: site(:)
        class(byte_sink_t), pointer, private :: sink => null()
        type(bytes_t), private :: held                 ! goes to the sink in large pieces
        type(bytes_t), private :: frame, rare, table
        integer(int64), private :: framed = 0, frame_begin = 0      ! pages with a text, and those before the open frame
        type(column_writer_t), private :: time, language, frame_first, frame_place
        type(dictionary_writer_t), private :: common, sparse
        character(len=255), private :: rare_first = '', rare_last = ''
        integer, private :: rare_first_n = 0, rare_last_n = 0
        type(zstd_write_work_t), allocatable, private :: work
    end type index_writer_t

contains

    subroutine writer_open(w, sink)
        type(index_writer_t), intent(out) :: w
        class(byte_sink_t), intent(in), target :: sink
        w%sink => sink
        allocate (w%work, w%site(1024))
        call texts_clear(w%sites)
    end subroutine writer_open

    subroutine writer_put(w, bytes)
        type(index_writer_t), intent(inout) :: w
        integer(int8), intent(in), contiguous :: bytes(:)
        w%written = w%written + size(bytes)
        call add_bytes(w%held, bytes)
        if (w%held%n >= HELD_BYTES) call writer_flush(w)
    end subroutine writer_put

    subroutine writer_flush(w)
        type(index_writer_t), intent(inout) :: w
        if (w%status%ok() .and. w%held%n > 0) call w%sink%put(w%held%b(:w%held%n), w%status)
        w%held%n = 0
    end subroutine writer_flush

    ! --- pages ----------------------------------------------------------------

    subroutine writer_site(w, key, number)
        !! A number for the site, by `site_key`.
        type(index_writer_t), intent(inout) :: w
        character(len=*), intent(in) :: key
        integer(int32), intent(out) :: number
        logical :: is_new
        call number_of(w%sites, key, number, is_new)
    end subroutine writer_site

    subroutine writer_page(w, lengths, time, language, site)
        !! The next page. `lengths` are levels, `time` counts minutes since 1970.
        type(index_writer_t), intent(inout) :: w
        integer, intent(in) :: lengths(FIELDS), language
        integer(int64), intent(in) :: time
        integer(int32), intent(in) :: site
        integer(int32), allocatable :: grown(:)
        integer :: f
        do f = 1, FIELDS
            call add_byte(w%lengths(f), lengths(f))
        end do
        call column_add(w%time, time)
        call column_add(w%language, int(language, int64))
        w%pages = w%pages + 1
        if (w%pages > size(w%site)) then
            allocate (grown(2 * size(w%site)))
            grown(:w%pages - 1) = w%site(:w%pages - 1)
            call move_alloc(grown, w%site)
        end if
        w%site(w%pages) = site
    end subroutine writer_page

    subroutine writer_text(w, record)
        !! What is shown of the next page, by `add_record`.
        type(index_writer_t), intent(inout) :: w
        integer(int8), intent(in), contiguous :: record(:)
        call add_number(w%frame, size(record, kind=int64))
        call add_bytes(w%frame, record)
        w%framed = w%framed + 1
        if (w%frame%n >= FRAME_BYTES) call close_frame(w)
    end subroutine writer_text

    subroutine close_frame(w)
        type(index_writer_t), intent(inout) :: w
        type(bytes_t) :: packed
        integer(int64) :: n
        integer :: status
        if (w%frame%n == 0) return
        call reserve(packed, zstd_bound(w%frame%n))
        call zstd_compress_into(w%frame%b(:w%frame%n), packed%b, n, status, w%work, LEVEL)
        w%frame%n = 0
        call column_add(w%frame_place, w%written)
        call writer_put(w, packed%b(:n))
        call column_add(w%frame_first, w%frame_begin)
        w%frame_begin = w%framed
    end subroutine close_frame

    subroutine writer_frame(w, packed, pages)
        !! A frame of another file, with `pages` pages.
        type(index_writer_t), intent(inout) :: w
        integer(int8), intent(in), contiguous :: packed(:)
        integer(int64), intent(in) :: pages
        call close_frame(w)
        call column_add(w%frame_place, w%written)
        call writer_put(w, packed)
        call column_add(w%frame_first, w%framed)
        w%framed = w%framed + pages
        w%frame_begin = w%framed
    end subroutine writer_frame

    subroutine writer_texts_done(w)
        !! Behind the last text and before the first term.
        type(index_writer_t), intent(inout) :: w
        call close_frame(w)
        call column_add(w%frame_place, w%written)
        call column_add(w%frame_first, w%framed)
    end subroutine writer_texts_done

    ! --- terms ----------------------------------------------------------------

    subroutine writer_rare(w, term, pages, record)
        !! A term with fewer than 128 pages.
        type(index_writer_t), intent(inout) :: w
        character(len=*), intent(in) :: term
        integer(int32), intent(in) :: pages
        integer(int8), intent(in), contiguous :: record(:)
        integer :: shared
        shared = 0
        if (w%rare%n == 0) then
            w%rare_first(:len(term)) = term
            w%rare_first_n = len(term)
        else
            do shared = 0, min(len(term), w%rare_last_n) - 1
                if (term(shared + 1:shared + 1) /= w%rare_last(shared + 1:shared + 1)) exit
            end do
        end if
        call add_byte(w%rare, shared)
        call add_byte(w%rare, len(term) - shared)
        call add_text(w%rare, term(shared + 1:))
        call add_number(w%rare, int(pages, int64))
        call add_number(w%rare, size(record, kind=int64))
        call add_bytes(w%rare, record)
        w%rare_last(:len(term)) = term
        w%rare_last_n = len(term)
        if (w%rare%n >= RARE_BYTES) call close_rare(w)
    end subroutine writer_rare

    subroutine close_rare(w)
        type(index_writer_t), intent(inout) :: w
        if (w%rare%n == 0) return
        call dictionary_add(w%sparse, w%rare_first(:w%rare_first_n), place_and_length(w%written, w%rare%n))
        call writer_put(w, w%rare%b(:w%rare%n))
        w%rare%n = 0
    end subroutine close_rare

    subroutine writer_list(w, term, list)
        !! A term with 128 pages or more.
        type(index_writer_t), intent(inout) :: w
        character(len=*), intent(in) :: term
        type(list_writer_t), intent(inout) :: list
        call dictionary_add(w%common, term, w%table%n)
        call list_finish(list, w%written, w%table)
        call writer_put(w, list%pages%b(:list%pages%n))
        call writer_put(w, list%positions%b(:list%positions%n))
    end subroutine writer_list

    ! --- the part that stays local ----------------------------------------------

    subroutine writer_finish(w)
        type(index_writer_t), intent(inout) :: w
        type(bytes_t) :: top
        integer(int64) :: places(SECTIONS + 1), first
        integer :: f, k
        call close_rare(w)
        first = w%written
        do f = 1, FIELDS
            if (w%pages > 0) call add_bytes(top, w%lengths(f)%b(:w%lengths(f)%n))
            w%lengths(f)%n = 0
        end do
        places(SECTION_LENGTHS) = 0
        places(SECTION_TIME) = top%n
        call column_finish(w%time, top)
        places(SECTION_LANGUAGE) = top%n
        call column_finish(w%language, top)
        places(SECTION_SITE) = top%n
        call add_sites(w, top, places(SECTION_SITES))
        places(SECTION_FRAME_FIRST) = top%n
        call column_finish(w%frame_first, top)
        places(SECTION_FRAME_PLACE) = top%n
        call column_finish(w%frame_place, top)
        places(SECTION_COMMON) = top%n
        call dictionary_finish(w%common, w%table%n, top)
        places(SECTION_TABLES) = top%n
        if (w%table%n > 0) call add_bytes(top, w%table%b(:w%table%n))
        places(SECTION_SPARSE) = top%n
        call dictionary_finish(w%sparse, huge(0_int64), top)
        places(SECTIONS + 1) = top%n
        call add_long(top, w%pages)
        call add_long(top, first)
        do k = 1, SECTIONS + 1
            call add_long(top, places(k))
        end do
        call add_text(top, MAGIC)
        call writer_put(w, top%b(:top%n))
        call writer_flush(w)
    end subroutine writer_finish

    subroutine add_sites(w, top, place)
        !! The site of each page, then the names of the sites. The numbers
        !! follow the order of the names.
        type(index_writer_t), intent(inout) :: w
        type(bytes_t), intent(inout) :: top
        integer(int64), intent(out) :: place
        type(dictionary_writer_t) :: names
        type(column_writer_t) :: site
        integer(int32), allocatable :: order(:), rank(:)
        integer(int64) :: k, a, b
        call sort_texts(w%sites, order)
        allocate (rank(size(order)))
        do k = 1, size(order)
            rank(order(k)) = int(k - 1, int32)
            call text_of(w%sites, order(k), a, b)
            call dictionary_add(names, w%sites%bytes(a:b), k - 1)
        end do
        do k = 1, w%pages
            call column_add(site, int(rank(w%site(k)), int64))
        end do
        call column_finish(site, top)
        place = top%n
        call dictionary_finish(names, int(size(order), int64), top)
    end subroutine add_sites

end module fortsearch_writer
