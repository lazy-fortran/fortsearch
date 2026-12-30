module fortsearch_phrases
    !! Whether the words of a phrase stand side by side in a text. A word of
    !! the text may stand for one word of the phrase, or with its parts for
    !! several that follow each other.
    use iso_fortran_env, only: int64, real32
    use fortsearch_finder
    use fortsearch_question
    use fortsearch_terms, only: terms_t, terms_of_word, WHOLE
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: find_phrase, meets_phrases

    integer, parameter, public :: PAGE_TEXTS = 4                  ! title, headings, text and address of a page

    type, public :: text_t
        character(len=:), allocatable :: text
    end type text_t

contains

    subroutine meets_phrases(q, texts, language, meets)
        !! Whether a page with these texts has what is asked for as a phrase.
        type(question_t), intent(in) :: q
        type(text_t), intent(in) :: texts(PAGE_TEXTS)
        integer, intent(in) :: language
        logical, intent(out) :: meets
        type(finder_t), allocatable :: f
        real(real32) :: weight(TERMS_IN_QUESTION)
        logical :: has(PHRASES_MAX)
        integer :: k, p, begin
        weight = 1
        has = .false.
        allocate (f)
        call finder_open(f, language, q, .true., weight)
        do k = 1, PAGE_TEXTS
            call finder_run(f, q, texts(k)%text, 1, len(texts(k)%text), .false.)
            do p = 1, q%phrases
                if (has(p)) cycle
                call find_phrase(f, q, q%phrase(p), texts(k)%text, begin)
                has(p) = begin > 0
            end do
        end do
        meets = .true.
        do p = 1, q%phrases
            meets = meets .and. (has(p) .eqv. q%phrase(p)%role == REQUIRED_GROUP)
        end do
    end subroutine meets_phrases

    subroutine find_phrase(f, q, phrase, text, begin)
        !! The first byte of the first place, or 0. `f` has the words of the
        !! question in this text.
        type(finder_t), intent(in) :: f
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        character(len=*), intent(in) :: text
        integer, intent(out) :: begin
        integer(int64) :: ended                              ! bit j: the first j words of the phrase end here
        integer :: k
        logical :: found
        begin = 0
        ended = 0
        do k = 1, f%n
            if (k > 1) then
                if (.not. are_neighbours(text, f%found(k - 1)%last, f%found(k)%first)) ended = 0
            end if
            call read_on(f, q, phrase, text(f%found(k)%first:f%found(k)%last), ended, found)
            if (.not. found) cycle
            begin = f%found(max(1, k - phrase%n + 1))%first
            return
        end do
    end subroutine find_phrase

    pure logical function are_neighbours(text, last, first)
        !! No word lies between.
        character(len=*), intent(in) :: text
        integer, intent(in) :: last, first
        type(words_t) :: words
        type(word_t) :: word
        call next_word(text(last + 1:first - 1), words, word)
        are_neighbours = word%n == 0
    end function are_neighbours

    subroutine read_on(f, q, phrase, piece, ended, found)
        !! One more word of the text.
        type(finder_t), intent(in) :: f
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        character(len=*), intent(in) :: piece
        integer(int64), intent(inout) :: ended
        logical, intent(out) :: found
        type(words_t) :: words
        type(word_t) :: word
        type(terms_t) :: terms
        integer(int64) :: as_whole, in_part, here
        integer :: place, k
        call next_word(piece, words, word)
        call terms_of_word(word%text(:word%n), f%language, terms)
        as_whole = 0
        do k = 1, terms%count
            if (terms%kind(k) == WHOLE) as_whole = ior(as_whole, words_with(q, phrase, terms%text(k) (:terms%n(k))))
        end do
        as_whole = iand(shiftl(ibset(ended, 0), 1), as_whole)
        in_part = 0
        found = btest(as_whole, phrase%n)
        if (terms%places > 1) then
            in_part = ended
            do place = 0, terms%places - 1
                here = 0
                do k = 1, terms%count
                    if (terms%kind(k) == WHOLE .or. terms%place(k) /= place) cycle
                    here = ior(here, words_with(q, phrase, terms%text(k) (:terms%n(k))))
                end do
                in_part = iand(shiftl(ibset(in_part, 0), 1), here)
                found = found .or. btest(in_part, phrase%n)
            end do
        end if
        ended = ior(as_whole, in_part)
    end subroutine read_on

    pure integer(int64) function words_with(q, phrase, term) result(places)
        !! Bit j: the j-th word of the phrase has the term.
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        character(len=*), intent(in) :: term
        integer :: t, j
        places = 0
        do t = 1, q%terms
            if (q%term(t)%n /= len(term)) cycle
            if (q%term(t)%text(:len(term)) /= term) cycle
            do j = 1, phrase%n
                if (phrase%unit(j) == q%term(t)%unit) places = ibset(places, j)
            end do
        end do
    end function words_with

end module fortsearch_phrases
