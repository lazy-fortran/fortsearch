module fortsearch_index
    !! An index file as a search sees it: the part that stays local is in
    !! memory, the rest is asked for by ranges.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_bytes, only: long_at, text_equal
    use fortsearch_columns, only: column_t, column_open, column_group, column_last_not_above
    use fortsearch_dictionary, only: dictionary_t, dictionary_open, dictionary_find, entry_t
    use fortsearch_layout
    use fortsearch_lists, only: blocks_t, blocks_read
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_pairs, only: filter_bytes, FILTER_LEVELS
    use fortsearch_storage, only: block_reader_t, range_t, NAME_MAX
    implicit none
    private
    public :: index_language, index_open, index_open_bytes, index_close, index_remove, index_list, index_short_block, &
        index_frame, index_pairs, is_removed

    type, public :: index_t
        character(len=NAME_MAX) :: name = ''
        integer(int64) :: pages = 0
        integer(int64) :: blocks_bytes = 0                          ! what may be missing locally
        integer(int8), pointer, contiguous :: top(:) => null()      ! what may not
        type(column_t) :: time, language, site, frame_first, frame_place, pair_level, pair_place
        type(dictionary_t) :: sites, long, sparse
        integer(int64) :: tables = 0
        integer(int64) :: section(SECTIONS + 1) = 0
        integer(int64), allocatable :: removed(:)                   ! a bit for each page
        logical, private :: is_owner = .false.
    end type index_t

contains

    subroutine index_open(index, reader, name, file_bytes, status)
        !! Reads what stays local. `file_bytes` is the size of the file.
        type(index_t), intent(out) :: index
        class(block_reader_t), intent(inout) :: reader
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: file_bytes
        type(status_t), intent(out) :: status
        integer(int8), target :: footer(FOOTER_BYTES)
        integer(int8), pointer, contiguous :: top(:)
        type(range_t) :: range(1)
        integer(int64) :: first
        status = status_fail(STD_ERR_FORMAT, 'no index file: '//trim(name))
        if (file_bytes < FOOTER_BYTES) return
        range(1)%file = name
        range(1)%first = file_bytes - FOOTER_BYTES
        range(1)%length = FOOTER_BYTES
        call reader%read(range, footer, status)
        if (.not. status%ok()) return
        first = long_at(footer, 8_int64)
        call check_magic(footer, name, status)
        if (.not. status%ok()) return
        if (first < 0 .or. first > file_bytes - FOOTER_BYTES) then
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(name))
            return
        end if
        range(1)%first = first
        range(1)%length = file_bytes - first
        allocate (top(range(1)%length))
        call reader%read(range, top, status)
        if (status%ok()) call index_open_bytes(index, name, top, status)
        index%top => top
        index%is_owner = .true.
        if (.not. status%ok()) call index_close(index)
    end subroutine index_open

    subroutine index_open_bytes(index, name, top, status)
        !! `top` is the end of the file from the byte on that its footer names,
        !! for example mapped into memory. It has to stay there.
        type(index_t), intent(out) :: index
        character(len=*), intent(in) :: name
        integer(int8), intent(in), target, contiguous :: top(:)
        type(status_t), intent(out) :: status
        integer(int64) :: footer
        integer :: k
        logical :: ok
        call check_magic(top, name, status)
        if (.not. status%ok()) return
        status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(name))
        footer = size(top, kind=int64) - FOOTER_BYTES
        if (footer < 0) return
        index%name = name
        index%top => top
        index%pages = long_at(top, footer)
        index%blocks_bytes = long_at(top, footer + 8)
        do k = 1, SECTIONS + 1
            index%section(k) = long_at(top, footer + 8 * (k + 1))
        end do
        if (index%section(1) /= 0 .or. index%section(SECTIONS + 1) /= footer) return
        if (any(index%section(2:) < index%section(:SECTIONS))) return
        if (index%pages < 0 .or. index%pages >= huge(0_int32)) return
        index%tables = index%section(SECTION_TABLES)
        ok = .true.
        call open_column(index, SECTION_TIME, index%pages, index%time, ok)
        call open_column(index, SECTION_LANGUAGE, index%pages, index%language, ok)
        call open_column(index, SECTION_SITE, index%pages, index%site, ok)
        call open_column(index, SECTION_FRAME_FIRST, -1_int64, index%frame_first, ok)
        call open_column(index, SECTION_FRAME_PLACE, index%frame_first%count, index%frame_place, ok)
        call open_column(index, SECTION_PAIR_LEVEL, index%pages, index%pair_level, ok)
        call open_column(index, SECTION_PAIR_PLACE, index%pair_level%groups + 1, index%pair_place, ok)
        call open_dictionary(index, SECTION_SITES, index%sites, ok)
        call open_dictionary(index, SECTION_LONG, index%long, ok)
        call open_dictionary(index, SECTION_SPARSE, index%sparse, ok)
        if (ok) status = status_t()
    end subroutine index_open_bytes

    subroutine check_magic(bytes, name, status)
        !! The last 8 bytes name the version of the format.
        integer(int8), intent(in), contiguous :: bytes(:)
        character(len=*), intent(in) :: name
        type(status_t), intent(out) :: status
        integer(int64) :: place
        integer :: n
        place = size(bytes, kind=int64) - len(MAGIC)
        n = len(MAGIC) - 1
        if (text_equal(bytes, place, MAGIC)) return
        if (text_equal(bytes, place, MAGIC(:n))) then
            status = status_fail(STD_ERR_FORMAT, 'index file has another version of the format and has to be built again: '// &
                trim(name))
        else
            status = status_fail(STD_ERR_FORMAT, 'no index file: '//trim(name))
        end if
    end subroutine check_magic

    subroutine open_column(index, section, expected, column, ok)
        type(index_t), intent(in) :: index
        integer, intent(in) :: section
        integer(int64), intent(in) :: expected
        type(column_t), intent(inout) :: column
        logical, intent(inout) :: ok
        logical :: is_good
        call column_open(index%top, index%section(section), index%section(section + 1), column, is_good)
        if (expected >= 0) is_good = is_good .and. column%count == expected
        ok = ok .and. is_good
    end subroutine open_column

    subroutine open_dictionary(index, section, dictionary, ok)
        type(index_t), intent(in) :: index
        integer, intent(in) :: section
        type(dictionary_t), intent(inout) :: dictionary
        logical, intent(inout) :: ok
        logical :: is_good
        call dictionary_open(index%top, index%section(section), index%section(section + 1), dictionary, is_good)
        ok = ok .and. is_good
    end subroutine open_dictionary

    subroutine index_close(index)
        type(index_t), intent(inout) :: index
        if (index%is_owner .and. associated(index%top)) deallocate (index%top)
        nullify (index%top)
        index%is_owner = .false.
        index%pages = 0
        if (allocated(index%removed)) deallocate (index%removed)
    end subroutine index_close

    subroutine index_remove(index, page)
        !! No search gives this page any more, and a merge leaves it out. The
        !! caller keeps the list of removed pages, since the file never changes.
        type(index_t), intent(inout) :: index
        integer(int64), intent(in) :: page
        integer(int64) :: word
        if (page < 0 .or. page >= index%pages) return
        if (.not. allocated(index%removed)) allocate (index%removed(0:index%pages / 64), source=0_int64)
        word = shiftr(page, 6)
        index%removed(word) = ibset(index%removed(word), int(iand(page, 63_int64)))
    end subroutine index_remove

    pure logical function is_removed(index, page)
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: page
        is_removed = .false.
        if (allocated(index%removed)) is_removed = btest(index%removed(shiftr(page, 6)), int(iand(page, 63_int64)))
    end function is_removed

    subroutine index_list(index, term, blocks, found, ok)
        !! The blocks of a term that occurs in 2048 pages or more.
        type(index_t), intent(in) :: index
        character(len=*), intent(in) :: term
        type(blocks_t), intent(inout) :: blocks
        logical, intent(out) :: found, ok
        type(entry_t) :: entry
        integer(int64) :: next, last
        found = .false.
        ok = .true.
        call dictionary_find(index%top, index%long, term, entry, next)
        if (entry%number == 0) return
        if (entry%key(:entry%n) /= term .or. entry%n /= len(term)) return
        found = .true.
        last = index%section(SECTION_TABLES + 1)
        ok = entry%value >= 0 .and. next >= entry%value .and. next <= last - index%tables
        if (.not. ok) return
        call blocks_read(index%top, index%tables + entry%value, index%tables + next, index%pages, blocks, ok)
        if (.not. ok) return
        ok = blocks%place(blocks%n) + blocks%length(blocks%n) <= index%blocks_bytes
    end subroutine index_list

    subroutine index_short_block(index, term, place, length)
        !! The only block that can have the record of a term with fewer pages. Length 0 if there is none.
        type(index_t), intent(in) :: index
        character(len=*), intent(in) :: term
        integer(int64), intent(out) :: place, length
        type(entry_t) :: entry
        integer(int64) :: next
        place = 0
        length = 0
        call dictionary_find(index%top, index%sparse, term, entry, next)
        if (entry%number == 0) return
        place = place_of_block(entry%value)
        length = length_of_block(entry%value)
        if (place + length > index%blocks_bytes) length = 0
    end subroutine index_short_block

    subroutine index_frame(index, page, place, length, first, behind, ok)
        !! The compressed texts among which is that of the page, the first page
        !! there and the one behind the last.
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: page
        integer(int64), intent(out) :: place, length, first, behind
        logical, intent(out) :: ok
        integer(int64) :: number, next
        length = 0
        place = 0
        call column_last_not_above(index%top, index%frame_first, page, number, first, behind)
        ok = number >= 0 .and. behind > page
        if (.not. ok) return
        call one_of(index, index%frame_place, number, place)
        call one_of(index, index%frame_place, number + 1, next)
        length = next - place
        ok = place >= 0 .and. length > 0 .and. next <= index%blocks_bytes
    end subroutine index_frame

    subroutine index_pairs(index, page, place, length, level, ok)
        !! The filter with the pairs of words of the page, and its level.
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: page
        integer(int64), intent(out) :: place, length
        integer, intent(out) :: level
        logical, intent(out) :: ok
        integer(int64) :: levels(PACK_MAX)
        integer :: k
        place = 0
        length = 0
        level = 0
        call column_group(index%top, index%pair_level, page / PACK_MAX, levels, ok)
        if (.not. ok) return
        call one_of(index, index%pair_place, page / PACK_MAX, place)
        ok = place >= 0
        do k = 1, int(mod(page, int(PACK_MAX, int64))) + 1
            ok = ok .and. levels(k) >= 0 .and. levels(k) <= FILTER_LEVELS
            if (.not. ok) return
            place = place + length
            level = int(levels(k))
            length = filter_bytes(level)
        end do
        ok = place + length <= index%blocks_bytes
    end subroutine index_pairs

    integer function index_language(index, page) result(language)
        !! That of the page, or -1 if the bytes are damaged.
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: page
        integer(int64) :: value
        call one_of(index, index%language, page, value)
        language = int(value)
    end function index_language

    subroutine one_of(index, column, number, value)
        !! -1 if the bytes are damaged.
        type(index_t), intent(in) :: index
        type(column_t), intent(in) :: column
        integer(int64), intent(in) :: number
        integer(int64), intent(out) :: value
        integer(int64) :: values(PACK_MAX)
        logical :: ok
        call column_group(index%top, column, number / PACK_MAX, values, ok)
        value = -1
        if (ok) value = values(mod(number, int(PACK_MAX, int64)) + 1)
    end subroutine one_of

end module fortsearch_index
