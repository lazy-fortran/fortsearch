module fortsearch_phrases
    !! Whether the words of a phrase stand side by side in a text. A word of
    !! the text may stand for one word of the phrase, or with its parts for
    !! several that follow each other.
    use iso_fortran_env, only: int64, real32
    use fortsearch_finder
    use fortsearch_question
    use fortsearch_terms, only: terms_t, terms_of_word, analysis_of, WHOLE
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: find_phrase, meets_phrases

    integer, parameter, public :: PAGE_TEXTS = 4                  ! title, headings, text and address of a page

    type, public :: text_t
        character(len=:), allocatable :: text
    end type text_t

contains

    subroutine meets_phrases(q, weight, texts, language, meets)
        !! Whether a page with these texts has what is asked for as a phrase.
        !! Its rarest word is looked for, then only its surroundings are read.
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)                ! of the terms
        type(text_t), intent(in) :: texts(PAGE_TEXTS)
        integer, intent(in) :: language
        logical, intent(out) :: meets
        type(finder_t), allocatable :: rare, all_words
        integer :: k, p
        logical :: has
        meets = .true.
        do p = 1, q%phrases
            if (allocated(rare)) deallocate (rare, all_words)
            allocate (rare, all_words)
            call finder_open(rare, language, q, weight, [rarest_unit(q, weight, q%phrase(p))])
            call finder_open(all_words, language, q, weight, q%phrase(p)%unit(:q%phrase(p)%n))
            has = .false.
            do k = 1, PAGE_TEXTS
                if (.not. has) call look_around(rare, all_words, q, q%phrase(p), texts(k)%text, has)
            end do
            meets = has .eqv. q%phrase(p)%role == REQUIRED_GROUP
            if (.not. meets) return
        end do
    end subroutine meets_phrases

    pure integer function rarest_unit(q, weight, phrase) result(unit)
        !! The word with the largest weight. Among those without one, in an
        !! excluded phrase, the longest.
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        type(phrase_t), intent(in) :: phrase
        real(real32) :: value, highest
        integer :: t
        unit = phrase%unit(1)
        highest = 0
        do t = 1, q%terms
            if (all(phrase%unit(:phrase%n) /= q%term(t)%unit)) cycle
            value = weight(t) + 1.0e-6_real32 * q%term(t)%n
            if (value <= highest) cycle
            highest = value
            unit = q%term(t)%unit
        end do
    end function rarest_unit

    subroutine look_around(rare, all_words, q, phrase, text, has)
        type(finder_t), intent(inout) :: rare, all_words
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        character(len=*), intent(in) :: text
        logical, intent(out) :: has
        integer :: k, first, last, begin
        has = .false.
        call finder_run(rare, q, text, 1, len(text))
        do k = 1, rare%n
            call surroundings(text, phrase%n - 1, rare%found(k)%first, rare%found(k)%last, first, last)
            call finder_run(all_words, q, text, first, last)
            call find_phrase(all_words, q, phrase, text, begin)
            has = begin > 0
            if (has) return
        end do
    end subroutine look_around

    pure subroutine surroundings(text, wanted, word_first, word_last, first, last)
        !! From a space to a space, with `wanted` words before and behind the word.
        character(len=*), intent(in) :: text
        integer, intent(in) :: wanted, word_first, word_last
        integer, intent(out) :: first, last
        integer :: from, seen
        seen = 0
        first = word_first
        do
            from = first
            do while (first > 1)
                if (text(first - 1:first - 1) <= ' ') exit
                first = first - 1
            end do
            seen = seen + words_in(text(first:from - 1))
            if (seen >= wanted .or. first == 1) exit
            first = first - 1
        end do
        seen = 0
        last = word_last
        do
            from = last
            do while (last < len(text))
                if (text(last + 1:last + 1) <= ' ') exit
                last = last + 1
            end do
            seen = seen + words_in(text(from + 1:last))
            if (seen >= wanted .or. last == len(text)) exit
            last = last + 1
        end do
    end subroutine surroundings

    pure integer function words_in(text) result(n)
        character(len=*), intent(in) :: text
        type(words_t) :: words
        type(word_t) :: word
        n = 0
        do
            call next_word(text, words, word)
            if (word%n == 0) return
            n = n + 1
        end do
    end function words_in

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
        integer :: place, k, analysis
        call next_word(piece, words, word)
        call terms_of_word(word%text(:word%n), f%language, terms)
        analysis = analysis_of(f%language)
        as_whole = 0
        do k = 1, terms%count
            if (terms%kind(k) == WHOLE) as_whole = ior(as_whole, &
                words_with(q, phrase, analysis, terms%text(k) (:terms%n(k))))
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
                    here = ior(here, words_with(q, phrase, analysis, terms%text(k) (:terms%n(k))))
                end do
                in_part = iand(shiftl(ibset(in_part, 0), 1), here)
                found = found .or. btest(in_part, phrase%n)
            end do
        end if
        ended = ior(as_whole, in_part)
    end subroutine read_on

    pure integer(int64) function words_with(q, phrase, analysis, term) result(places)
        !! Bit j: the j-th word of the phrase has the term in the language of the text.
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        integer, intent(in) :: analysis
        character(len=*), intent(in) :: term
        integer :: t, j
        places = 0
        do t = 1, q%terms
            if (q%term(t)%n /= len(term) .or. .not. q%term(t)%is_of(analysis)) cycle
            if (q%term(t)%text(:len(term)) /= term) cycle
            do j = 1, phrase%n
                if (phrase%unit(j) == q%term(t)%unit) places = ibset(places, j)
            end do
        end do
    end function words_with

end module fortsearch_phrases
