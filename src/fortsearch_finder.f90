module fortsearch_finder
    !! Where the words of a question stand in a text. Most of it is passed over
    !! by a look at the first letters: only pieces between spaces in which a
    !! term may begin are taken apart into words.
    use iso_fortran_env, only: int64, real32
    use fortsearch_question
    use fortsearch_terms, only: terms_t, terms_of_word
    use fortsearch_words, only: words_t, word_t, next_word, JOINT
    implicit none
    private
    public :: finder_open, finder_keep, finder_run

    integer, parameter, public :: PASSAGE_BYTES = 240         ! from the first to the last word of the question
    integer, parameter :: GERMAN = 26 * 3 + 4 + 1             ! language_number('de')
    integer, parameter :: LETTERS = 4                         ! of a term that are looked at
    integer, parameter :: LOOK = 63                           ! bit of characters that fold or join
    integer, parameter :: REMEMBERED = 64

    type, public :: found_word_t
        integer :: first = 0, last = 0                        ! bytes
        integer(int64) :: units = 0                           ! of the question
        integer(int64) :: written = 0                         ! those of them that stand there as in the question
    end type found_word_t

    type :: known_word_t
        character(len=24) :: text = ''
        integer :: n = 0
        integer(int64) :: units = 0, written = 0
    end type known_word_t

    type, public :: finder_t
        integer :: language = 0
        logical :: has(TERMS_IN_QUESTION) = .false.           ! terms that are looked for
        integer(int64) :: may_begin(0:255, LETTERS) = 0       ! a bit for each term that has this byte at this place
        integer(int64) :: wanted = 0                          ! units
        real(real32) :: weight(0:UNITS_MAX) = 0               ! of the units
        type(known_word_t) :: known(0:REMEMBERED - 1)
        integer :: n = 0
        integer :: enough = 0                                 ! up to here all words stand together, or n
        type(found_word_t), allocatable :: found(:)
    end type finder_t

contains

    pure subroutine finder_open(f, language, q, weight, units)
        !! For all words that add to the score, or for those with these units.
        !! `weight(t)` is that of term t.
        type(finder_t), intent(inout) :: f
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        integer, intent(in), optional :: units(:)
        character(len=*), parameter :: SIGNS = "'-_.,"
        integer :: t, k, l, c
        allocate (f%found(64))
        f%language = language
        f%has = q%term%weight > 0
        do t = 1, q%terms
            if (present(units)) f%has(t) = any(units == q%term(t)%unit)
            if (.not. f%has(t)) cycle
            f%wanted = ibset(f%wanted, q%term(t)%unit)
            f%weight(q%term(t)%unit) = max(f%weight(q%term(t)%unit), weight(t))
            l = merge(LETTERS, min(2, q%term(t)%n), q%term(t)%n > LETTERS)
            do k = 1, LETTERS
                if (k > l) then
                    f%may_begin(:, k) = ibset(f%may_begin(:, k), mod(t, LOOK))
                    cycle
                end if
                c = ichar(q%term(t)%text(k:k))
                f%may_begin(c, k) = ibset(f%may_begin(c, k), mod(t, LOOK))
                if (c >= 97 .and. c <= 122) f%may_begin(c - 32, k) = ibset(f%may_begin(c - 32, k), mod(t, LOOK))
            end do
        end do
        f%may_begin(128:, 1) = ibset(f%may_begin(128:, 1), LOOK)
        do k = 1, len(SIGNS)
            f%may_begin(ichar(SIGNS(k:k)), 1) = ibset(f%may_begin(ichar(SIGNS(k:k)), 1), LOOK)
        end do
        if (language /= GERMAN) return
        do k = 1, 6
            c = ichar('aouAOU' (k:k))                          ! ae is written for ä
            f%may_begin(c, 1) = ibset(f%may_begin(c, 1), LOOK)
        end do
    end subroutine finder_open

    subroutine finder_keep(f, language, q, weight)
        !! For all words of the question, and what the finder knows from other
        !! pages of this question in the same language stays.
        type(finder_t), allocatable, intent(inout) :: f
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        if (allocated(f)) then
            if (f%language == language) return
            deallocate (f)
        end if
        allocate (f)
        call finder_open(f, language, q, weight)
    end subroutine finder_keep

    subroutine finder_run(f, q, text, first, last, least)
        !! The words of the question in text(first:last). With `least` only up
        !! to a place where all of them stand together, but at least up to this byte.
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        integer, intent(in), optional :: least
        integer :: k, begin, behind, until
        logical :: is_open
        f%n = 0
        is_open = present(least)
        until = last
        k = first
        do while (k <= until)
            if (f%may_begin(ichar(text(k:k)), 1) == 0) then
                k = k + 1
                cycle
            end if
            if (.not. may_be_here(f, text, k)) then
                k = k + 1
                cycle
            end if
            begin = k
            do while (begin > first)
                if (text(begin - 1:begin - 1) <= ' ') exit
                begin = begin - 1
            end do
            behind = k + 1
            do while (behind <= last)
                if (text(behind:behind) <= ' ') exit
                behind = behind + 1
            end do
            call read_piece(f, q, text(begin:behind - 1), begin - 1)
            if (is_open) then
                if (is_complete(f)) then
                    is_open = .false.
                    f%enough = f%n
                    until = min(last, max(least, behind))
                end if
            end if
            k = behind + 1
        end do
        if (is_open .or. .not. present(least)) f%enough = f%n
    end subroutine finder_run

    pure logical function may_be_here(f, text, k)
        !! Whether a term may begin at the byte `k`, or the word around it is
        !! written in another way than its term.
        type(finder_t), intent(in) :: f
        character(len=*), intent(in) :: text
        integer, intent(in) :: k
        integer(int64) :: terms
        integer :: j, next
        terms = f%may_begin(ichar(text(k:k)), 1)
        may_be_here = .true.
        if (btest(terms, LOOK)) then
            if (ichar(text(k:k)) >= 128) return
            if (k > 1 .and. k < len(text)) then
                next = ichar(text(k + 1:k + 1))
                if (scan(text(k:k), 'aouAOU') > 0) then
                    if (ior(next, 32) == ichar('e')) return
                else if (text(k - 1:k - 1) > '/' .and. next > ichar('/')) then
                    return
                end if
            end if
            terms = ibclr(terms, LOOK)
        end if
        do j = 2, LETTERS
            next = ichar(' ')
            if (k + j - 1 <= len(text)) next = ichar(text(k + j - 1:k + j - 1))
            terms = iand(terms, f%may_begin(next, j))
        end do
        may_be_here = terms /= 0
    end function may_be_here

    subroutine read_piece(f, q, piece, before)
        !! Words of a piece without spaces, behind `before` bytes of the text.
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: piece
        integer, intent(in) :: before
        type(found_word_t), allocatable :: grown(:)
        type(words_t) :: words
        type(word_t) :: word
        integer(int64) :: units, written
        do
            call next_word(piece, words, word)
            if (word%n == 0) return
            call units_of(f, q, word%text(:word%n), units, written)
            if (units == 0) cycle
            if (f%n == size(f%found)) then
                allocate (grown(2 * f%n))
                grown(:f%n) = f%found
                call move_alloc(grown, f%found)
            end if
            f%n = f%n + 1
            f%found(f%n) = found_word_t(before + word%first, before + word%last, units, written)
        end do
    end subroutine read_piece

    subroutine units_of(f, q, word, units, written)
        !! Units of the question that the word has, and those that are written like it. The same words come again and again.
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: word
        integer(int64), intent(out) :: units, written
        type(terms_t) :: terms
        integer :: k, t, slot
        slot = 0
        do k = 1, len(word)
            slot = iand(31 * slot + ichar(word(k:k)), 65535)
        end do
        slot = mod(slot, REMEMBERED)
        associate (known => f%known(slot))
            if (known%n == len(word)) then
                if (known%text(:known%n) == word) then
                    units = known%units
                    written = known%written
                    return
                end if
            end if
            units = 0
            terms%count = 0
            if (may_have(f, word)) call terms_of_word(word, f%language, terms)
            do k = 1, terms%count
                do t = 1, q%terms
                    if (.not. f%has(t) .or. q%term(t)%n /= terms%n(k)) cycle
                    if (q%term(t)%text(:terms%n(k)) == terms%text(k) (:terms%n(k))) units = ibset(units, q%term(t)%unit)
                end do
            end do
            written = 0
            if (units /= 0) then
                do k = 1, q%groups
                    if (q%group(k)%written == word) written = ibset(written, q%group(k)%whole)
                end do
                written = iand(written, units)
            end if
            if (len(word) > len(known%text)) return
            known = known_word_t(word, len(word), units, written)
        end associate
    end subroutine units_of

    pure logical function may_have(f, word)
        !! Whether a term may begin in the word without its dots and signs, on
        !! German pages with ae for ä or without.
        type(finder_t), intent(in) :: f
        character(len=*), intent(in) :: word
        character(len=len(word)) :: plain
        integer :: k, n, m
        may_have = .true.
        n = 0
        do k = 1, len(word)
            if (scan(word(k:k), char(195)//"'"//JOINT) > 0) cycle
            n = n + 1
            select case (word(k:k))
            case ('ä' (2:2))
                plain(n:n) = 'a'
            case ('ö' (2:2))
                plain(n:n) = 'o'
            case ('ü' (2:2))
                plain(n:n) = 'u'
            case default
                if (ichar(word(k:k)) >= 128) return            ! also ß, which becomes ss
                plain(n:n) = word(k:k)
            end select
        end do
        may_have = begins_in(f, plain(:n))
        if (may_have .or. f%language /= GERMAN) return
        m = min(1, n)
        do k = 2, n
            if (plain(k:k) == 'e' .and. scan(plain(k - 1:k - 1), 'aou') > 0) cycle
            m = m + 1
            plain(m:m) = plain(k:k)
        end do
        may_have = begins_in(f, plain(:m))
    end function may_have

    pure logical function begins_in(f, word)
        type(finder_t), intent(in) :: f
        character(len=*), intent(in) :: word
        integer(int64) :: terms
        integer :: k, j, c
        begins_in = .true.
        do k = 1, len(word)
            terms = ibclr(f%may_begin(ichar(word(k:k)), 1), LOOK)
            do j = 2, LETTERS
                if (terms == 0) exit
                c = ichar(' ')
                if (k + j - 1 <= len(word)) c = ichar(word(k + j - 1:k + j - 1))
                terms = iand(terms, f%may_begin(c, j))
            end do
            if (terms /= 0) return
        end do
        begins_in = .false.
    end function begins_in

    pure logical function is_complete(f)
        !! Whether the last words found have all units and stand together.
        type(finder_t), intent(in) :: f
        integer(int64) :: units
        integer :: k
        units = 0
        do k = f%n, 1, -1
            if (f%found(f%n)%last - f%found(k)%first >= PASSAGE_BYTES) exit
            units = ior(units, f%found(k)%units)
        end do
        is_complete = units == f%wanted
    end function is_complete

end module fortsearch_finder
