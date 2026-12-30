module fortsearch_passages
    !! The part of a text that shows most words of the question.
    use iso_fortran_env, only: int64, real32
    use fortsearch_question
    use fortsearch_terms, only: terms_t, terms_of_word
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: find_passage

    integer, parameter, public :: MARKS_MAX = 24
    integer, parameter :: PASSAGE_WORDS = 45, LEAD_WORDS = 6
    integer, parameter :: GERMAN = 26 * 3 + 4 + 1             ! language_number('de')
    real(real32), parameter :: AGAIN = 0.05_real32            ! what a word counts that is there already

    type, public :: passage_t
        integer :: first = 1, last = 0                        ! bytes of the text
        integer :: marks = 0
        integer :: mark(2, MARKS_MAX) = 0                     ! first and last byte of words of the question, in the text
    end type passage_t

contains

    subroutine find_passage(text, language, q, weight, passage)
        !! `weight(t)` is that of term t of the question.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(passage_t), intent(out) :: passage
        integer, allocatable :: bytes(:, :)
        integer(int64), allocatable :: units(:)
        integer :: n, k, begin, last
        call read_words(text, language, q, bytes, units, n)
        if (n == 0) return
        call best_window(q, weight, units(:n), begin)
        begin = lead(text, bytes, begin)
        last = min(n, begin + PASSAGE_WORDS - 1)
        passage%first = bytes(1, begin)
        passage%last = bytes(2, last)
        do k = begin, last
            if (units(k) == 0) cycle
            if (passage%marks == MARKS_MAX) exit
            passage%marks = passage%marks + 1
            passage%mark(:, passage%marks) = bytes(:, k)
        end do
    end subroutine find_passage

    subroutine read_words(text, language, q, bytes, units, n)
        !! Place of each word and the units of the question that it has.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        integer, allocatable, intent(out) :: bytes(:, :)
        integer(int64), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n
        integer, allocatable :: more_bytes(:, :)
        integer(int64), allocatable :: more_units(:)
        type(words_t) :: words
        type(word_t) :: word
        type(terms_t) :: terms
        integer :: k, t
        allocate (bytes(2, 1024), units(1024))
        n = 0
        do
            call next_word(text, words, word)
            if (word%n == 0) return
            if (n == size(units)) then
                allocate (more_bytes(2, 2 * n), more_units(2 * n))
                more_bytes(:, :n) = bytes
                more_units(:n) = units
                call move_alloc(more_bytes, bytes)
                call move_alloc(more_units, units)
            end if
            n = n + 1
            bytes(:, n) = [word%first, word%last]
            units(n) = 0
            if (.not. may_have(word%text(:word%n), language, q)) cycle
            call terms_of_word(word%text(:word%n), language, terms)
            do k = 1, terms%count
                do t = 1, q%terms
                    if (q%term(t)%weight <= 0 .or. q%term(t)%n /= terms%n(k)) cycle
                    if (q%term(t)%text(:terms%n(k)) == terms%text(k) (:terms%n(k))) units(n) = ibset(units(n), q%term(t)%unit)
                end do
            end do
        end do
    end subroutine read_words

    pure logical function may_have(word, language, q)
        !! Quick test: a term begins as the word or one of its parts does, if
        !! these are plain letters. Stemming changes only the end.
        character(len=*), intent(in) :: word
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        integer :: t, k, l, n
        may_have = .true.
        do k = 1, len(word)
            if (iachar(word(k:k)) > 127) return
            if (word(k:k) /= 'e' .or. k == 1 .or. language /= GERMAN) cycle
            if (scan(word(k - 1:k - 1), 'aou') > 0) return         ! ae is written for ä
        end do
        do t = 1, q%terms
            n = q%term(t)%n
            l = merge(4, min(2, n), n >= 5)
            do k = 1, len(word) - l + 1
                if (word(k:k) /= q%term(t)%text(1:1)) cycle
                if (word(k:k + l - 1) == q%term(t)%text(:l)) return
            end do
        end do
        may_have = .false.
    end function may_have

    subroutine best_window(q, weight, units, best)
        !! The first word of the best window that begins with a word of the question.
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        integer(int64), intent(in) :: units(:)
        integer, intent(out) :: best
        real(real32) :: value, highest, of_unit(0:UNITS_MAX)
        integer(int64) :: seen, new
        integer :: k, j, u, t
        of_unit = 0
        do t = 1, q%terms
            of_unit(q%term(t)%unit) = max(of_unit(q%term(t)%unit), weight(t))
        end do
        best = 1
        highest = 0
        do k = 1, size(units)
            if (units(k) == 0) cycle
            seen = 0
            value = 0
            do j = k, min(size(units), k + PASSAGE_WORDS - LEAD_WORDS - 1)
                new = units(j)
                do while (new /= 0)
                    u = trailz(new)
                    new = ibclr(new, u)
                    value = value + merge(AGAIN, 1.0_real32, btest(seen, u)) * of_unit(u)
                    seen = ibset(seen, u)
                end do
            end do
            if (value > highest) then
                highest = value
                best = k
            end if
        end do
    end subroutine best_window

    pure integer function lead(text, bytes, begin) result(first)
        !! Some words earlier, or the begin of the sentence if it is nearer.
        character(len=*), intent(in) :: text
        integer, intent(in) :: bytes(:, :), begin
        do first = begin, max(2, begin - LEAD_WORDS + 1), -1
            if (scan(text(bytes(2, first - 1) + 1:bytes(1, first) - 1), '.!?'//achar(10)) > 0) return
        end do
    end function lead

end module fortsearch_passages
