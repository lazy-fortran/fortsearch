module fortsearch_layout
    !! Sections of the part of an index file that stays local, and what the
    !! blocks in front of it contain. FORMAT.md describes all bytes.
    use iso_fortran_env, only: int8, int64
    use fortsearch_bytes, only: bytes_t, add_number, add_text, read_number
    implicit none
    private
    public :: place_and_length, place_of_block, length_of_block, site_key, address_host, add_record, read_record

    integer, parameter, public :: SECTIONS = 11
    integer, parameter, public :: SECTION_TIME = 1, SECTION_LANGUAGE = 2, SECTION_SITE = 3, SECTION_SITES = 4, &
        SECTION_FRAME_FIRST = 5, SECTION_FRAME_PLACE = 6, SECTION_LONG = 7, SECTION_TABLES = 8, SECTION_SPARSE = 9, &
        SECTION_PAIR_LEVEL = 10, SECTION_PAIR_PLACE = 11
    character(len=8), parameter, public :: MAGIC = 'fsearch3'
    integer(int64), parameter, public :: FOOTER_BYTES = 8 * (SECTIONS + 3) + len(MAGIC)

    integer, parameter, public :: IDENTITY_BYTES = 32

    type, public :: record_t
        !! Where the parts of a record lie in its bytes: from first + 1 to last.
        integer(int64) :: address(2) = 0, title(2) = 0, headings(2) = 0, identity(2) = 0, body(2) = 0
        integer(int64) :: time = 0, language = 0
    end type record_t

contains

    pure integer(int64) function place_and_length(place, length)
        integer(int64), intent(in) :: place, length
        place_and_length = ior(shiftl(place, 23), min(length, 8388607_int64))
    end function place_and_length

    pure integer(int64) function place_of_block(joined)
        integer(int64), intent(in) :: joined
        place_of_block = shiftr(joined, 23)
    end function place_of_block

    pure integer(int64) function length_of_block(joined)
        integer(int64), intent(in) :: joined
        length_of_block = iand(joined, 8388607_int64)
    end function length_of_block

    pure subroutine address_host(address, first, last)
        !! The name of the machine in https://user@name:80/path.
        character(len=*), intent(in) :: address
        integer, intent(out) :: first, last
        integer :: k
        first = index(address, '://')
        first = merge(first + 3, 1, first > 0)
        last = len(address)
        k = scan(address(first:), '/?#')
        if (k > 0) last = first + k - 2
        k = index(address(first:last), '@', back=.true.)
        first = first + k
        k = scan(address(first:last), ':')
        if (k > 0) last = first + k - 2
    end subroutine address_host

    pure subroutine site_key(host, key, n)
        !! The parts of the name backwards, separated by the character 1, so
        !! that a domain and all names in it are neighbours. Without www.
        character(len=*), intent(in) :: host
        character(len=255), intent(out) :: key
        integer, intent(out) :: n
        integer :: last, k, begin, j
        key = ''
        n = 0
        begin = 1
        if (len(host) > 4) then
            if (host(1:4) == 'www.') begin = 5
        end if
        last = len(host)
        do while (last >= begin)
            k = index(host(begin:last), '.', back=.true.) + begin - 1
            if (n > 0 .and. n < len(key)) then
                n = n + 1
                key(n:n) = achar(1)
            end if
            do j = k + 1, last
                if (n == len(key)) return
                n = n + 1
                key(n:n) = host(j:j)
                if (host(j:j) >= 'A' .and. host(j:j) <= 'Z') key(n:n) = achar(iachar(host(j:j)) + 32)
            end do
            last = k - 1
        end do
    end subroutine site_key

    subroutine add_record(a, address, title, headings, identity, time, language, body)
        !! What a hit shows. `identity` is the hash of the page.
        type(bytes_t), intent(inout) :: a
        character(len=*), intent(in) :: address, title, headings, identity, body
        integer(int64), intent(in) :: time
        integer, intent(in) :: language
        call add_number(a, max(time, 0_int64))
        call add_number(a, int(language, int64))
        call add_piece(a, address)
        call add_piece(a, title)
        call add_piece(a, headings)
        call add_piece(a, identity)
        call add_piece(a, body)
    end subroutine add_record

    subroutine add_piece(a, text)
        type(bytes_t), intent(inout) :: a
        character(len=*), intent(in) :: text
        call add_number(a, len(text, kind=int64))
        call add_text(a, text)
    end subroutine add_piece

    pure subroutine read_record(b, place, record, ok)
        !! The record behind the first `place` bytes.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        type(record_t), intent(out) :: record
        logical, intent(out) :: ok
        call read_number(b, place, record%time)
        call read_number(b, place, record%language)
        ok = record%time >= 0 .and. record%language >= 0 .and. record%language <= 676
        if (ok) call read_piece(b, place, record%address, ok)
        if (ok) call read_piece(b, place, record%title, ok)
        if (ok) call read_piece(b, place, record%headings, ok)
        if (ok) call read_piece(b, place, record%identity, ok)
        if (ok) call read_piece(b, place, record%body, ok)
    end subroutine read_record

    pure subroutine read_piece(b, place, piece, ok)
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int64), intent(out) :: piece(2)
        logical, intent(out) :: ok
        integer(int64) :: n
        piece = 0
        call read_number(b, place, n)
        ok = n >= 0 .and. n <= size(b, kind=int64) - place
        if (.not. ok) return
        piece = [place, place + n]
        place = place + n
    end subroutine read_piece

end module fortsearch_layout
