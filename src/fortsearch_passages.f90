module fortsearch_passages
    !! The part of a text that shows a phrase, or most words of the question.
    use iso_fortran_env, only: int64, real32
    use fortsearch_closeness, only: closeness_t, closeness_begin, closeness_pairs, closeness_title, CLOSENESS_BYTES
    use fortsearch_finder
    use fortsearch_phrases, only: find_phrase
    use fortsearch_question
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: find_passage, find_marks

    integer, parameter, public :: MARKS_MAX = 24
    integer, parameter :: PASSAGE_WORDS = 45, LEAD_WORDS = 6
    integer, parameter :: LEAD_BYTES = 120                    ! in which the words before them are looked for
    real(real32), parameter :: SECOND = 0.05_real32           ! what a word counts that is there a second time

    type, public :: passage_t
        integer :: first = 1, last = 0                        ! bytes of the text
        integer :: marks = 0
        integer :: mark(2, MARKS_MAX) = 0                     ! first and last byte of words of the question, in the text
    end type passage_t

contains

    subroutine find_passage(text, language, q, weight, f, passage, closeness)
        !! `weight(t)` is that of term t of the question, and `f` belongs to the question.
        !! `closeness` comes from `find_marks` in the title.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(finder_t), allocatable, intent(inout) :: f
        type(passage_t), intent(out) :: passage
        type(closeness_t), intent(inout), optional :: closeness
        integer :: begin, k
        if (len(text) == 0) return
        call finder_keep(f, language, q, weight)
        if (q%phrases == 0) then
            call finder_run(f, q, text, 1, len(text), merge(CLOSENESS_BYTES, 0, present(closeness)))
        else
            call finder_run(f, q, text, 1, len(text))
        end if
        if (present(closeness)) call closeness_pairs(closeness, f, text)
        begin = 0
        do k = 1, q%phrases
            if (begin == 0 .and. q%phrase(k)%role == REQUIRED_GROUP) call find_phrase(f, q, q%phrase(k), text, begin)
        end do
        if (begin == 0) call best_window(f, begin)
        call limit_passage(text, begin, passage)
        if (passage%last == 0 .or. f%n == 0) return
        call mark_words(f, q, text, passage)
    end subroutine find_passage

    subroutine find_marks(text, language, q, weight, f, passage, closeness)
        !! All words of the question in a short text, which is the passage.
        character(len=*), intent(in) :: text
        integer, intent(in) :: language
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(finder_t), allocatable, intent(inout) :: f
        type(passage_t), intent(out) :: passage
        type(closeness_t), intent(out), optional :: closeness
        call finder_keep(f, language, q, weight)
        if (present(closeness)) call closeness_begin(closeness, f, q)
        if (len(text) == 0) return
        passage%last = len(text)
        call mark_words(f, q, text, passage)
        if (present(closeness)) call closeness_title(closeness, f, text)
    end subroutine find_marks

    subroutine mark_words(f, q, text, passage)
        type(finder_t), intent(inout) :: f
        type(question_t), intent(in) :: q
        character(len=*), intent(in) :: text
        type(passage_t), intent(inout) :: passage
        integer :: k
        call finder_run(f, q, text, passage%first, passage%last)
        associate (n => passage%marks)
            n = 0
            do k = 1, f%n
                if (n > 0) then                            ! pairs of characters overlap
                    if (f%found(k)%first <= passage%mark(2, n)) then
                        passage%mark(2, n) = max(passage%mark(2, n), f%found(k)%last)
                        cycle
                    end if
                end if
                if (n == MARKS_MAX) exit
                n = n + 1
                passage%mark(:, n) = [f%found(k)%first, f%found(k)%last]
            end do
        end associate
    end subroutine mark_words

    pure subroutine best_window(f, begin)
        !! The first byte of the best window, where a word of the question begins.
        type(finder_t), intent(in) :: f
        integer, intent(out) :: begin
        real(real32) :: value, highest
        integer(int64) :: seen, again, new
        integer :: k, j, u
        begin = 1
        highest = -1
        do k = 1, f%enough
            seen = 0
            again = 0
            value = 0
            do j = k, f%enough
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
