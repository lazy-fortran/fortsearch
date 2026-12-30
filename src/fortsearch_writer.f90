module fortsearch_writer
    !! Writes an index file from its first to its last byte: pages with their
    !! texts, then their pairs of words, then terms by rising key. What stays local comes last.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t
    use fortzip_zstd, only: zstd_compress_into, zstd_bound, zstd_write_work_t
    use fortsearch_bytes, only: bytes_t, reserve, add_bytes, add_text, add_number, add_long
    use fortsearch_columns, only: column_writer_t, column_add, column_finish
    use fortsearch_dictionary, only: dictionary_writer_t, dictionary_add, dictionary_finish
    use fortsearch_hash, only: texts_t, texts_clear, number_of, text_of
    use fortsearch_keys, only: KEY_BYTES
    use fortsearch_layout
    use fortsearch_lists, only: list_writer_t, list_finish
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_short
    use fortsearch_sorting, only: sort_texts
    use fortsearch_storage, only: byte_sink_t
    implicit none
    private
    public :: writer_open, writer_site, writer_page, writer_text, writer_frame, writer_texts_done, &
        writer_pairs, writer_pairs_done, writer_term, writer_finish

    integer, parameter :: FRAME_BYTES = 16384         ! of texts, compressed together
    integer, parameter, public :: FRAME_PAGES = 32            ! at most, because a hit unpacks a whole frame for its address
    integer, parameter :: LEVEL = 3
    integer(int64), parameter :: HELD_BYTES = 4194304

    type, public :: index_writer_t
        type(status_t) :: status                       ! of the first fault. Later calls do nothing
        integer(int64) :: pages = 0
        integer(int64) :: written = 0
        type(texts_t), private :: sites
        integer(int32), allocatable, private :: site(:)
        class(byte_sink_t), pointer, private :: sink => null()
        type(bytes_t), private :: held                 ! goes to the sink in large pieces
        type(bytes_t), private :: frame, table
        integer(int64), private :: framed = 0, frame_begin = 0      ! pages with a text, and those before the open frame
        type(column_writer_t), private :: time, language, frame_first, frame_place, pair_level, pair_place
        type(dictionary_writer_t), private :: long, sparse
        type(short_t), private :: short                ! terms with few pages
        character(len=KEY_BYTES), private :: short_first = ''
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

    subroutine writer_page(w, time, language, site)
        !! The next page. `time` counts minutes since 1970.
        type(index_writer_t), intent(inout) :: w
        integer, intent(in) :: language
        integer(int64), intent(in) :: time
        integer(int32), intent(in) :: site
        integer(int32), allocatable :: grown(:)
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
        if (w%frame%n >= FRAME_BYTES .or. w%framed - w%frame_begin == FRAME_PAGES) call close_frame(w)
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
        !! Behind the last text and before the first pairs.
        type(index_writer_t), intent(inout) :: w
        call close_frame(w)
        call column_add(w%frame_place, w%written)
        call column_add(w%frame_first, w%framed)
    end subroutine writer_texts_done

    subroutine writer_pairs(w, level, filter)
        !! The pairs of the next page, by `pairs_filter`.
        type(index_writer_t), intent(inout) :: w
        integer, intent(in) :: level
        integer(int8), intent(in), contiguous :: filter(:)
        if (mod(w%pair_level%count, int(PACK_MAX, int64)) == 0) call column_add(w%pair_place, w%written)
        call column_add(w%pair_level, int(level, int64))
        call writer_put(w, filter)
    end subroutine writer_pairs

    subroutine writer_pairs_done(w)
        !! Behind the last pairs and before the first term.
        type(index_writer_t), intent(inout) :: w
        call column_add(w%pair_place, w%written)
    end subroutine writer_pairs_done

    ! --- terms ----------------------------------------------------------------

    subroutine writer_term(w, key, list)
        !! The next term by rising key, with all its pages in `list`.
        type(index_writer_t), intent(inout) :: w
        character(len=KEY_BYTES), intent(in) :: key
        type(list_writer_t), intent(inout) :: list
        integer :: n
        if (list%count < LONG_LIST) then
            n = int(list%count)
            if (w%short%terms == 0) w%short_first = key
            call short_add(w%short, key, list%page(:n), list%impact(:n))
            if (w%short%is_full) call close_short(w)
            return
        end if
        call list_finish(list, w%written)
        call dictionary_add(w%long, key, w%table%n)
        call add_bytes(w%table, list%table%b(:list%table%n))
        call writer_put(w, list%blocks%b(:list%blocks%n))
    end subroutine writer_term

    subroutine close_short(w)
        type(index_writer_t), intent(inout) :: w
        type(bytes_t) :: a
        if (w%short%terms == 0) return
        call short_write(w%short, a)
        call dictionary_add(w%sparse, w%short_first, place_and_length(w%written, a%n))
        call writer_put(w, a%b(:a%n))
    end subroutine close_short

    ! --- the part that stays local ----------------------------------------------

    subroutine writer_finish(w)
        type(index_writer_t), intent(inout) :: w
        type(bytes_t) :: top
        integer(int64) :: places(SECTIONS + 1), first
        integer :: k
        call close_short(w)
        first = w%written
        places(SECTION_TIME) = 0
        call column_finish(w%time, top)
        places(SECTION_LANGUAGE) = top%n
        call column_finish(w%language, top)
        places(SECTION_SITE) = top%n
        call add_sites(w, top, places(SECTION_SITES))
        places(SECTION_FRAME_FIRST) = top%n
        call column_finish(w%frame_first, top)
        places(SECTION_FRAME_PLACE) = top%n
        call column_finish(w%frame_place, top)
        places(SECTION_LONG) = top%n
        call dictionary_finish(w%long, w%table%n, top)
        places(SECTION_TABLES) = top%n
        if (w%table%n > 0) call add_bytes(top, w%table%b(:w%table%n))
        places(SECTION_SPARSE) = top%n
        call dictionary_finish(w%sparse, huge(0_int64), top)
        places(SECTION_PAIR_LEVEL) = top%n
        call column_finish(w%pair_level, top)
        places(SECTION_PAIR_PLACE) = top%n
        call column_finish(w%pair_place, top)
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
