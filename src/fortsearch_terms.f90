module fortsearch_terms
    !! The terms of the index that stand for a word. Pages and questions use the
    !! same ones: a page those of its language, a question those of every language.
    use fortsearch_words, only: WORD_MAX, JOINT
    use fortsearch_english, only: stem_english
    use fortsearch_german, only: stem_german, join_plural, A_UMLAUT, O_UMLAUT, U_UMLAUT, SHARP_S
    use fortsearch_compounds, only: split_compound, PARTS_MAX
    implicit none
    private
    public :: terms_of_word, language_number, language_name, analysis_of

    integer, parameter, public :: TERM_MAX = 72, TERMS_MAX = 40
    integer, parameter, public :: OTHER_LANGUAGE = 0
    integer, parameter, public :: WHOLE = 1, PART = 2          ! kinds of terms
    integer, parameter, public :: ANALYSES = 3                 ! the last one without stems
    integer, parameter :: NAME_PARTS_MAX = 12
    integer, parameter :: LETTERS_MAX = 2 * WORD_MAX

    type, public :: terms_t
        integer :: count = 0
        integer :: places = 1                    ! how many places in the text the word takes
        character(len=TERM_MAX) :: text(TERMS_MAX) = ''
        integer :: n(TERMS_MAX) = 0              ! bytes
        integer :: place(TERMS_MAX) = 0          ! from 0
        integer :: kind(TERMS_MAX) = 0
    end type terms_t

contains

    pure integer function language_number(name) result(number)
        !! 1 to 676 for a name of two letters by ISO 639, 0 for everything else.
        character(len=*), intent(in) :: name
        integer :: a, b
        number = OTHER_LANGUAGE
        if (len(name) < 2) return
        a = ior(iachar(name(1:1)), 32) - 97
        b = ior(iachar(name(2:2)), 32) - 97
        if (min(a, b) < 0 .or. max(a, b) > 25) return
        if (len(name) > 2) then
            if (scan(name(3:3), ' -_') == 0) return
        end if
        number = 26 * a + b + 1
    end function language_number

    pure integer function analysis_of(language) result(number)
        !! Languages with the same number have the same terms for each word.
        integer, intent(in) :: language
        number = 3
        if (language == language_number('en')) number = 1
        if (language == language_number('de')) number = 2
    end function analysis_of

    pure character(len=2) function language_name(number) result(name)
        integer, intent(in) :: number
        name = ''
        if (number > 0) name = achar(97 + (number - 1) / 26)//achar(97 + mod(number - 1, 26))
    end function language_name

    pure subroutine terms_of_word(word, language, terms)
        !! `word` as `next_word` gives it, `language` as `language_number` does.
        character(len=*), intent(in) :: word
        integer, intent(in) :: language
        type(terms_t), intent(inout) :: terms
        integer :: first(NAME_PARTS_MAX), last(NAME_PARTS_MAX), parts, k
        character(len=1) :: separator
        terms%count = 0
        terms%places = 1
        if (is_number(word)) then
            call add_number(word, terms)
            if (terms%count > 0) return
        end if
        separator = JOINT
        call find_parts(word, first, last, parts)
        if (parts <= 1) then
            call add_simple(word, language, WHOLE, 0, terms)
            return
        end if
        call add_without(word, separator, terms)
        do k = 1, parts
            call add_simple(word(first(k):last(k)), language, PART, k - 1, terms)
        end do
        terms%places = parts
    end subroutine terms_of_word

    pure subroutine add_term(text, kind, place, terms)
        character(len=*), intent(in) :: text
        integer, intent(in) :: kind, place
        type(terms_t), intent(inout) :: terms
        integer :: k, n
        n = min(len(text), TERM_MAX)
        if (n == 0 .or. terms%count == TERMS_MAX) return
        do k = 1, terms%count
            if (terms%place(k) /= place .or. terms%n(k) /= n) cycle
            if (terms%text(k) (:n) == text(:n)) return
        end do
        terms%count = terms%count + 1
        terms%text(terms%count) (:n) = text(:n)
        terms%n(terms%count) = n
        terms%kind(terms%count) = kind
        terms%place(terms%count) = place
    end subroutine add_term

    pure subroutine add_without(word, signs, terms)
        !! The word without these signs.
        character(len=*), intent(in) :: word, signs
        type(terms_t), intent(inout) :: terms
        character(len=len(word)) :: text
        integer :: k, n
        n = 0
        do k = 1, len(word)
            if (index(signs, word(k:k)) > 0) cycle
            n = n + 1
            text(n:n) = word(k:k)
        end do
        call add_plain(text(:n), WHOLE, 0, terms)
    end subroutine add_without

    pure logical function is_number(word)
        character(len=*), intent(in) :: word
        is_number = verify(word, '0123456789.') == 0
    end function is_number

    pure subroutine add_number(word, terms)
        !! 3.14 is one term, 1.000 also 1000, 1.000.000 only 1000000. Other
        !! numbers with several points, such as dates, have parts.
        character(len=*), intent(in) :: word
        type(terms_t), intent(inout) :: terms
        integer :: k, begin, points
        logical :: are_groups
        points = 0
        begin = 1
        are_groups = .true.
        do k = 1, len(word) + 1
            if (k <= len(word)) then
                if (word(k:k) /= '.') cycle
                points = points + 1
            end if
            if (begin == 1) then
                are_groups = k - begin <= 3 .and. word(1:1) /= '0'
            else
                are_groups = are_groups .and. k - begin == 3
            end if
            begin = k + 1
        end do
        if (points > 1 .and. .not. are_groups) return
        if (points <= 1) call add_term(word, WHOLE, 0, terms)
        if (points > 0 .and. are_groups) call add_without(word, '.', terms)
    end subroutine add_number

    pure subroutine find_parts(word, first, last, parts)
        !! The parts of a name in a program or of a date. Parts that begin with
        !! a capital letter count if none is a single letter.
        character(len=*), intent(in) :: word
        integer, intent(out) :: first(:), last(:), parts
        character(len=3) :: signs
        integer :: k, begin
        signs = '_'//JOINT//'_'
        if (is_number(word)) signs = '...'
        begin = 1
        do k = 1, len(word) + 1
            if (k <= len(word)) then
                if (word(k:k) /= JOINT) cycle
            end if
            if (k - begin < 2) signs(2:2) = signs(1:1)
            begin = k + 1
        end do
        parts = 0
        begin = 1
        do k = 1, len(word) + 1
            if (k <= len(word)) then
                if (index(signs, word(k:k)) == 0) cycle
            end if
            if (k > begin .and. parts < size(first)) then
                parts = parts + 1
                first(parts) = begin
                last(parts) = k - 1
            end if
            begin = k + 1
        end do
    end subroutine find_parts

    pure subroutine add_simple(word, language, kind, place, terms)
        !! The stem of a word without parts, and those of the parts of a compound.
        character(len=*), intent(in) :: word
        integer, intent(in) :: language, kind, place
        type(terms_t), intent(inout) :: terms
        character(len=LETTERS_MAX) :: letters, stem
        character(len=len(word)) :: bare
        integer :: n, m, k
        m = 0
        do k = 1, len(word)
            if (word(k:k) == JOINT) cycle
            m = m + 1
            bare(m:m) = word(k:k)
        end do
        call to_letters(bare(:m), letters, n)
        if (n > 0 .and. language == language_number('en')) then
            call without_dots(letters(:n), stem, m)
            call stem_english(stem, m)
            call add_plain(stem(:m), kind, place, terms)
        else if (n > 0 .and. language == language_number('de')) then
            stem = letters
            m = n
            call stem_german(stem, m)
            call join_plural(stem, m)
            call add_plain(stem(:m), kind, place, terms)
            call add_compound(letters(:n), place, terms)
        else
            k = 1
            if (m > 3) k = 1 + scan(bare(2:3), "'")        ! l'homme, d'or
            if (k > 1) k = k + 1
            call add_plain(bare(k:m), kind, place, terms)
        end if
    end subroutine add_simple

    pure subroutine to_letters(word, letters, n)
        !! One byte for each letter. `n` is 0 if the word has other letters than
        !! a to z, ä, ö, ü and ß.
        character(len=*), intent(in) :: word
        character(len=*), intent(inout) :: letters
        integer, intent(out) :: n
        integer :: k
        n = 0
        k = 1
        do while (k <= len(word))
            n = n + 1
            letters(n:n) = word(k:k)
            if ((word(k:k) >= 'a' .and. word(k:k) <= 'z') .or. word(k:k) == "'") then
                k = k + 1
                cycle
            end if
            if (k < len(word)) then
                select case (word(k:k + 1))
                case ('ä', 'ö', 'ü', 'ß')
                    letters(n:n) = char(iachar(word(k + 1:k + 1)) + 64)
                    k = k + 2
                    cycle
                end select
            end if
            n = 0
            return
        end do
    end subroutine to_letters

    pure subroutine without_dots(letters, text, n)
        character(len=*), intent(in) :: letters
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        integer :: k
        n = 0
        do k = 1, len(letters)
            n = n + 1
            select case (letters(k:k))
            case (A_UMLAUT)
                text(n:n) = 'a'
            case (O_UMLAUT)
                text(n:n) = 'o'
            case (U_UMLAUT)
                text(n:n) = 'u'
            case (SHARP_S)
                text(n:n + 1) = 'ss'
                n = n + 1
            case default
                text(n:n) = letters(k:k)
            end select
        end do
    end subroutine without_dots

    pure subroutine add_plain(word, kind, place, terms)
        !! Without dots and apostrophes.
        character(len=*), intent(in) :: word
        integer, intent(in) :: kind, place
        type(terms_t), intent(inout) :: terms
        character(len=len(word)) :: text
        integer :: k, n
        n = 0
        k = 1
        do while (k <= len(word))
            if (word(k:k) /= "'") then
                n = n + 1
                text(n:n) = word(k:k)
                if (k < len(word)) then
                    select case (word(k:k + 1))
                    case ('ä')
                        text(n:n) = 'a'
                        k = k + 1
                    case ('ö')
                        text(n:n) = 'o'
                        k = k + 1
                    case ('ü')
                        text(n:n) = 'u'
                        k = k + 1
                    case ('ß')
                        text(n:n + 1) = 'ss'
                        n = n + 1
                        k = k + 1
                    end select
                end if
            end if
            k = k + 1
        end do
        call add_term(text(:n), kind, place, terms)
    end subroutine add_plain

    pure subroutine add_compound(letters, place, terms)
        character(len=*), intent(in) :: letters
        integer, intent(in) :: place
        type(terms_t), intent(inout) :: terms
        character(len=LETTERS_MAX) :: parts(PARTS_MAX), text
        integer :: k, n, m
        if (index(letters, "'") > 0) return
        call without_dots(letters, text, m)
        call split_compound(text(:m), parts, n)
        do k = 1, n
            m = len_trim(parts(k))
            call stem_german(parts(k), m)
            call add_term(parts(k) (:m), PART, place, terms)
        end do
    end subroutine add_compound

end module fortsearch_terms
