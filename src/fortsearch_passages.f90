module fortsearch_passages
    !! The part of a text that shows most words of the question. Most of a text
    !! is passed over by a look at the first letters: only pieces between
    !! spaces in which a term may begin are taken apart into words.
    use iso_fortran_env, only: int64, real32
    use fortsearch_question
    use fortsearch_terms, only: terms_t, terms_of_word
    use fortsearch_words, only: words_t, word_t, next_word, JOINT
    implicit none
    private
    public :: find_passage, find_marks

    integer, parameter, public :: MARKS_MAX = 24
    integer, parameter :: PASSAGE_WORDS = 45, LEAD_WORDS = 6
    integer, parameter :: PASSAGE_BYTES = 240                 ! from the first to the last word of the question
    integer, parameter :: LEAD_BYTES = 120                    ! in which the words before them are looked for
    integer, parameter :: GERMAN = 26 * 3 + 4 + 1             ! language_number('de')
    integer, parameter :: LETTERS = 4                         ! of a term that are looked at
    integer, parameter :: LOOK = 63                           ! bit of characters that fold or join
    integer, parameter :: REMEMBERED = 64
    real(real32), parameter :: SECOND = 0.05_real32           ! what a word counts that is there a second time

    type, public :: passage_t
        integer :: first = 1, last = 0                        ! bytes of the text
        integer :: marks = 0
        integer :: mark(2, MARKS_MAX) = 0                     ! first and last byte of words of the question, in the text
    end type passage_t

    type :: found_word_t
        integer :: first = 0, last = 0                        ! bytes
        integer(int64) :: units = 0                           ! of the question
    end type found_word_t

    type :: known_word_t
        character(len=24) :: text = ''
        integer :: n = 0
        integer(int64) :: units = 0
    end type known_word_t

    type :: finder_t
        integer :: language = 0
        integer(int64) :: may_begin(0:255, LETTERS) = 0       ! a bit for each term that has this byte at this place
        integer(int64) :: wanted = 0                          ! units
        real(real32) :: weight(0:UNITS_MAX) = 0               ! of the units
        type(known_word_t) :: known(0:REMEMBERED - 1)
        integer :: n = 0
        type(found_word_t), allocatable :: found(:)
    end type finder_t

contains

    subroutine find_passage(text, language, q, weight, passage)
        !! `weight(t)` is that of term t of the question.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(passage_t), intent(out) :: passage
        type(finder_t), allocatable :: f
        integer :: begin
        allocate (f)
        call prepare(f, language, q, weight)
        call find_words(f, q, text, 1, len(text), .true.)
        begin = 1
        if (f%n > 0) call best_window(f, begin)
        call limit_passage(text, begin, passage)
        if (passage%last == 0 .or. f%n == 0) return
        call mark_words(f, q, text, passage)
    end subroutine find_passage

    subroutine find_marks(text, language, q, weight, passage)
        !! All words of the question in a short text, which is the passage.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(passage_t), intent(out) :: passage
        type(finder_t), allocatable :: f
        allocate (f)
        call prepare(f, language, q, weight)
        passage%last = len(text)
        call mark_words(f, q, text, passage)
    end subroutine find_marks

    subroutine mark_words(f, q, text, passage)
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: text
        type(passage_t), intent(inout) :: passage
        integer :: k
        call find_words(f, q, text, passage%first, passage%last, .false.)
        passage%marks = min(f%n, MARKS_MAX)
        do k = 1, passage%marks
            passage%mark(:, k) = [f%found(k)%first, f%found(k)%last]
        end do
    end subroutine mark_words

    pure subroutine prepare(f, language, q, weight)
        type(finder_t), intent(inout) :: f
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        character(len=*), parameter :: SIGNS = "'-_.,"
        integer :: t, k, l, c
        allocate (f%found(64))
        f%language = language
        do t = 1, q%terms
            if (q%term(t)%weight <= 0) cycle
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
    end subroutine prepare

    subroutine find_words(f, q, text, first, last, until_complete)
        !! The words of the question in text(first:last). With `until_complete`
        !! only up to a place where all of them stand together.
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        logical, intent(in) :: until_complete
        integer :: k, begin, behind
        f%n = 0
        k = first
        do while (k <= last)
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
            if (until_complete .and. is_complete(f)) return
            k = behind + 1
        end do
    end subroutine find_words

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
        integer(int64) :: units
        do
            call next_word(piece, words, word)
            if (word%n == 0) return
            call units_of(f, q, word%text(:word%n), units)
            if (units == 0) cycle
            if (f%n == size(f%found)) then
                allocate (grown(2 * f%n))
                grown(:f%n) = f%found
                call move_alloc(grown, f%found)
            end if
            f%n = f%n + 1
            f%found(f%n) = found_word_t(before + word%first, before + word%last, units)
        end do
    end subroutine read_piece

    subroutine units_of(f, q, word, units)
        !! Units of the question that the word has. The same words come again and again.
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: word
        integer(int64), intent(out) :: units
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
                    return
                end if
            end if
            units = 0
            terms%count = 0
            if (may_have(f, word)) call terms_of_word(word, f%language, terms)
            do k = 1, terms%count
                do t = 1, q%terms
                    if (q%term(t)%weight <= 0 .or. q%term(t)%n /= terms%n(k)) cycle
                    if (q%term(t)%text(:terms%n(k)) == terms%text(k) (:terms%n(k))) units = ibset(units, q%term(t)%unit)
                end do
            end do
            if (len(word) > len(known%text)) return
            known = known_word_t(word, len(word), units)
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

    pure subroutine best_window(f, begin)
        !! The first byte of the best window, where a word of the question begins.
        type(finder_t), intent(in) :: f
        integer, intent(out) :: begin
        real(real32) :: value, highest
        integer(int64) :: seen, again, new
        integer :: k, j, u
        begin = 1
        highest = -1
        do k = 1, f%n
            seen = 0
            again = 0
            value = 0
            do j = k, f%n
                if (f%found(j)%last - f%found(k)%first >= PASSAGE_BYTES .and. j > k) exit
                new = f%found(j)%units
                do while (new /= 0)
                    u = trailz(new)
                    new = ibclr(new, u)
                    if (.not. btest(seen, u)) then
                        value = value + f%weight(u)
                        seen = ibset(seen, u)
                    else if (.not. btest(again, u)) then
                        value = value + SECOND * f%weight(u)
                        again = ibset(again, u)
                    end if
                end do
            end do
            if (value <= highest) cycle
            highest = value
            begin = f%found(k)%first
        end do
    end subroutine best_window

    subroutine limit_passage(text, begin, passage)
        !! From some words before the byte `begin`, or from the begin of the
        !! sentence if it is nearer.
        character(len=*), intent(in) :: text
        integer, intent(in) :: begin
        type(passage_t), intent(inout) :: passage
        type(words_t) :: words
        type(word_t) :: word
        integer :: first(LEAD_WORDS), start, k, n
        start = begin
        k = scan(text(max(1, begin - LEAD_BYTES):begin - 1), ' '//achar(10))
        if (k > 0) start = max(1, begin - LEAD_BYTES) + k
        if (begin <= LEAD_BYTES) start = 1
        first = 0
        n = start
        do
            call next_word(text(start:), words, word)
            if (word%n == 0) return
            if (first(1) == 0 .or. scan(text(n:start + word%first - 2), '.!?'//achar(10)) > 0) first = start + word%first - 1
            if (start + word%first - 1 >= begin) exit
            first = [first(2:), start + word%first - 1]
            n = start + word%last
        end do
        passage%first = first(1)
        words = words_t()
        do k = 1, PASSAGE_WORDS
            call next_word(text(passage%first:), words, word)
            if (word%n == 0) exit
            passage%last = passage%first + word%last - 1
        end do
    end subroutine limit_passage

end module fortsearch_passages
