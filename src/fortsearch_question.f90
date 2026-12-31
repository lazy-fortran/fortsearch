module fortsearch_question
    !! What is asked for:
    !!
    !!     word            pages with it come first
    !!     +word           only pages with it
    !!     -word           no pages with it
    !!     "some words"    only pages with them side by side, with - in front none of these
    !!     site:orf.at     only this domain and those in it
    !!     lang:de  after:2026-01-31  before:2026
    use iso_fortran_env, only: int32, int64, real32
    use fortsearch_layout, only: address_host, site_key
    use fortsearch_terms, only: terms_t, terms_of_word, language_number, analysis_of, ANALYSES, WHOLE, PART, &
        TERM_MAX, OTHER_LANGUAGE
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: question_parse, question_clear

    integer, parameter, public :: TERMS_IN_QUESTION = 192, GROUPS_MAX = 40, UNITS_MAX = 62, PHRASES_MAX = 8, SITES_MAX = 8
    integer, parameter, public :: OPTIONAL_GROUP = 1, REQUIRED_GROUP = 2, EXCLUDED_GROUP = 3
    integer, parameter :: ROOM = 16                              ! terms that a word may need
    real(real32), parameter :: PARTS_WEIGHT = 0.6_real32         ! of all parts of a word together

    type, public :: question_term_t
        !! A term. Terms of the same unit are forms of one word or of one part.
        character(len=TERM_MAX) :: text = ''
        integer :: n = 0
        integer :: unit = 0
        real(real32) :: weight = 0                               ! 0: only its presence counts
        logical :: is_sought = .true.                            ! not for the words of an excluded phrase
        logical :: is_of(ANALYSES) = .false.                     ! pages of these languages may have it for the word
    end type question_term_t

    type, public :: group_t
        !! A word of the question. A page has it if it has unit `whole`, or all
        !! the units first_part to last_part, if there are any.
        integer :: role = OPTIONAL_GROUP
        integer :: whole = 0, first_part = 0, last_part = -1
        character(len=TERM_MAX) :: written = ''                  ! in small letters, cut if it is longer
    end type group_t

    type, public :: phrase_t
        !! The words of a phrase are required words. Whether they stand side
        !! by side only the text of the page tells.
        integer :: role = REQUIRED_GROUP
        integer :: n = 0
        integer :: unit(GROUPS_MAX) = 0                          ! of the words
    end type phrase_t

    type, public :: question_t
        integer :: terms = 0, groups = 0, units = 0, phrases = 0
        type(question_term_t) :: term(TERMS_IN_QUESTION)
        type(group_t) :: group(GROUPS_MAX)
        type(phrase_t) :: phrase(PHRASES_MAX)
        integer :: sites = 0
        character(len=255) :: site(SITES_MAX) = ''               ! by `site_key`
        integer :: site_n(SITES_MAX) = 0
        integer :: language = OTHER_LANGUAGE                     ! 0: every one
        integer(int64) :: after = 0, before = huge(0_int64)      ! seconds since 1970, `before` itself excluded
        logical :: is_cut = .false.                              ! there was more than fits
    end type question_t

contains

    subroutine question_clear(q)
        type(question_t), intent(out) :: q
        q%terms = 0
    end subroutine question_clear

    subroutine question_parse(text, q, all_words)
        !! With `all_words` a word without a sign counts as one with +.
        character(len=*), intent(in) :: text
        type(question_t), intent(out) :: q
        logical, intent(in), optional :: all_words
        integer :: k, last, role, usual
        usual = OPTIONAL_GROUP
        if (present(all_words)) usual = merge(REQUIRED_GROUP, OPTIONAL_GROUP, all_words)
        call find_language(text, q)
        k = 1
        do while (k <= len(text))
            if (text(k:k) <= ' ') then
                k = k + 1
                cycle
            end if
            role = usual
            if (k < len(text)) then
                if (index('+-', text(k:k)) > 0 .and. text(k + 1:k + 1) > ' ') then
                    role = merge(REQUIRED_GROUP, EXCLUDED_GROUP, text(k:k) == '+')
                    k = k + 1
                end if
            end if
            if (text(k:k) == '"') then
                last = index(text(k + 1:), '"')
                last = merge(k + last - 1, len(text), last > 0)
                call add_phrase(q, text(k + 1:last), merge(EXCLUDED_GROUP, REQUIRED_GROUP, role == EXCLUDED_GROUP))
                k = last + 2
                cycle
            end if
            last = scan(text(k:), ' "'//achar(9)//achar(10)//achar(13))
            last = merge(k + last - 2, len(text), last > 0)
            call add_piece(q, text(k:last), role)
            k = last + 1
        end do
    end subroutine question_parse

    subroutine find_language(text, q)
        !! First of all, since pages of a known language need no other forms of the words.
        character(len=*), intent(in) :: text
        type(question_t), intent(inout) :: q
        integer :: k
        k = index(' '//text, ' lang:')
        if (k > 0 .and. k + 6 <= len(text)) q%language = language_number(text(k + 5:k + 6))
    end subroutine find_language

    subroutine add_piece(q, piece, role)
        !! Something without spaces and quotation marks.
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: piece
        integer, intent(in) :: role
        type(words_t) :: words
        type(word_t) :: word
        integer :: k, n, unit
        k = index(piece, ':')
        if (k > 1 .and. k < len(piece)) then
            select case (piece(:k - 1))
            case ('site')
                call add_site(q, piece(k + 1:))
                return
            case ('lang')
                return
            case ('after')
                if (seconds_of(piece(k + 1:)) >= 0) q%after = seconds_of(piece(k + 1:))
                return
            case ('before')
                if (seconds_of(piece(k + 1:)) >= 0) q%before = seconds_of(piece(k + 1:))
                return
            end select
        end if
        n = 0
        do
            call next_word(piece, words, word)
            if (word%n == 0) exit
            n = n + 1
        end do
        if (n > 1 .and. role == EXCLUDED_GROUP) then
            call add_phrase(q, piece, role)
            return
        end if
        words = words_t()
        do
            call next_word(piece, words, word)
            if (word%n == 0) exit
            call add_word(q, word%text(:word%n), role, unit)
        end do
    end subroutine add_piece

    subroutine add_site(q, address)
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: address
        integer :: first, last
        call address_host(address, first, last)
        if (last < first) return
        if (q%sites == SITES_MAX) then
            q%is_cut = .true.
            return
        end if
        q%sites = q%sites + 1
        call site_key(address(first:last), q%site(q%sites), q%site_n(q%sites))
    end subroutine add_site

    pure integer(int64) function seconds_of(date) result(seconds)
        !! Begin of a year, a month or a day as 2026-12-31. -1 if it is none.
        character(len=*), intent(in) :: date
        integer :: year, month, day, status, y, m
        seconds = -1
        month = 1
        day = 1
        if (verify(date, '0123456789-') > 0 .or. (len(date) /= 4 .and. len(date) /= 7 .and. len(date) /= 10)) return
        read (date(:4), '(i4)', iostat=status) year
        if (status == 0 .and. len(date) >= 7) read (date(6:7), '(i2)', iostat=status) month
        if (status == 0 .and. len(date) == 10) read (date(9:10), '(i2)', iostat=status) day
        if (status /= 0 .or. year < 1970 .or. month < 1 .or. month > 12 .or. day < 1 .or. day > 31) return
        ! Days since March 1st of the year 0, with January and February in the year before.
        y = year - merge(1, 0, month < 3)
        m = month + merge(9, -3, month < 3)
        seconds = 86400_int64 * (365 * y + y / 4 - y / 100 + y / 400 + (153 * m + 2) / 5 + day - 1 - 719468)
    end function seconds_of

    subroutine new_group(q, role, group)
        type(question_t), intent(inout) :: q
        integer, intent(in) :: role
        integer, intent(out) :: group
        group = 0
        if (q%groups == GROUPS_MAX .or. q%units == UNITS_MAX) then
            q%is_cut = .true.
            return
        end if
        q%groups = q%groups + 1
        group = q%groups
        q%units = q%units + 1
        q%group(group) = group_t(role=role, whole=q%units)
    end subroutine new_group

    subroutine add_term(q, text, unit, weight, is_sought, analysis)
        !! If the unit does not have it.
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: text
        integer, intent(in) :: unit
        real(real32), intent(in) :: weight
        logical, intent(in) :: is_sought
        integer, intent(in) :: analysis
        logical :: is_of(ANALYSES)
        integer :: j
        is_of = analysis == ANALYSES                         ! names have their plain form in every language
        is_of(analysis) = .true.
        do j = 1, q%terms
            if (q%term(j)%unit /= unit .or. q%term(j)%text /= text) cycle
            q%term(j)%is_of = q%term(j)%is_of .or. is_of
            return
        end do
        if (q%terms == TERMS_IN_QUESTION) then
            q%is_cut = .true.
            return
        end if
        q%terms = q%terms + 1
        q%term(q%terms) = question_term_t(text, len(text), unit, weight, is_sought)
        q%term(q%terms)%is_of = is_of
    end subroutine add_term

    pure subroutine languages_of(q, languages, n)
        type(question_t), intent(in) :: q
        integer, intent(out) :: languages(3), n
        languages = [language_number('en'), language_number('de'), OTHER_LANGUAGE]
        n = 3
        if (q%language == OTHER_LANGUAGE) return
        languages(1) = q%language
        n = 1
    end subroutine languages_of

    subroutine add_word(q, word, role, own)
        !! `own` is the unit of the word, or 0 if there is no room.
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: word
        integer, intent(in) :: role
        integer, intent(out) :: own
        type(terms_t) :: terms
        integer :: languages(3), n, l, k, group, unit, ordinal, analysis
        own = 0
        call languages_of(q, languages, n)
        call terms_of_word(word, languages(1), terms)
        if (terms%count == 0) return
        own = unit_before(q, terms, role)
        if (own > 0) call share_unit(q, own, word)
        if (own > 0) return
        if (q%terms > TERMS_IN_QUESTION - ROOM) then
            q%is_cut = .true.
            return
        end if
        call new_group(q, role, group)
        if (group == 0) return
        own = q%group(group)%whole
        q%group(group)%written = word
        do l = 1, n
            if (l > 1) call terms_of_word(word, languages(l), terms)
            analysis = analysis_of(languages(l))
            ordinal = 0
            do k = 1, terms%count
                if (terms%kind(k) == WHOLE) call add_term(q, terms%text(k) (:terms%n(k)), &
                    q%group(group)%whole, weight_of(role, 1.0_real32), .true., analysis)
                if (terms%kind(k) /= PART .or. role == EXCLUDED_GROUP) cycle
                ordinal = ordinal + 1
                if (terms%places > 1) ordinal = terms%place(k) + 1
                call part_unit(q, group, ordinal, unit)
                if (unit > 0) call add_term(q, terms%text(k) (:terms%n(k)), unit, weight_of(role, PARTS_WEIGHT), &
                    .true., analysis)
            end do
        end do
        associate (g => q%group(group))
            do k = 1, q%terms
                if (q%term(k)%unit < g%first_part .or. q%term(k)%unit > g%last_part) cycle
                q%term(k)%weight = q%term(k)%weight / (g%last_part - g%first_part + 1)
            end do
        end associate
    end subroutine add_word

    pure real(real32) function weight_of(role, weight)
        integer, intent(in) :: role
        real(real32), intent(in) :: weight
        weight_of = weight
        if (role == EXCLUDED_GROUP) weight_of = 0
    end function weight_of

    pure integer function unit_before(q, terms, role) result(unit)
        !! That of an earlier word with the same first term and role, or 0.
        type(question_t), intent(in) :: q
        type(terms_t), intent(in) :: terms
        integer, intent(in) :: role
        integer :: j, g
        do g = 1, q%groups
            if (q%group(g)%role /= role) cycle
            unit = q%group(g)%whole
            do j = 1, q%terms
                if (q%term(j)%unit /= unit) cycle
                if (q%term(j)%text == terms%text(1) (:terms%n(1))) return
                exit
            end do
        end do
        unit = 0
    end function unit_before

    pure subroutine share_unit(q, unit, word)
        !! Two forms of a word, whose terms may differ in some languages. Then
        !! each language takes those of all.
        type(question_t), intent(inout) :: q
        integer, intent(in) :: unit
        character(len=*), intent(in) :: word
        integer :: k
        do k = 1, q%groups
            if (q%group(k)%whole == unit .and. q%group(k)%written == word) return
        end do
        do k = 1, q%terms
            if (q%term(k)%unit == unit) q%term(k)%is_of = .true.
        end do
    end subroutine share_unit

    subroutine part_unit(q, group, ordinal, unit)
        !! The unit of a part. The parts of a word have units that follow each other.
        type(question_t), intent(inout) :: q
        integer, intent(in) :: group, ordinal
        integer, intent(out) :: unit
        associate (g => q%group(group))
            if (g%first_part == 0) then
                g%first_part = q%units + 1
                g%last_part = q%units
            end if
            do while (g%last_part < g%first_part + ordinal - 1)
                if (q%units == UNITS_MAX) then
                    q%is_cut = .true.
                    unit = 0
                    return
                end if
                q%units = q%units + 1
                g%last_part = q%units
            end do
            unit = g%first_part + ordinal - 1
        end associate
    end subroutine part_unit

    subroutine add_phrase(q, text, role)
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: text
        integer, intent(in) :: role
        type(words_t) :: words
        type(word_t) :: word
        type(phrase_t) :: phrase
        integer :: n, unit
        n = 0
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            n = n + 1
        end do
        words = words_t()
        phrase%role = role
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            if (role == EXCLUDED_GROUP .and. n > 1) then
                call add_unsought(q, word%text(:word%n), unit)
            else
                call add_word(q, word%text(:word%n), role, unit)
            end if
            if (unit == 0 .or. phrase%n == GROUPS_MAX) exit
            phrase%n = phrase%n + 1
            phrase%unit(phrase%n) = unit
        end do
        if (phrase%n < 2) return
        if (q%phrases == PHRASES_MAX) then
            q%is_cut = .true.
            return
        end if
        q%phrases = q%phrases + 1
        q%phrase(q%phrases) = phrase
    end subroutine add_phrase

    subroutine add_unsought(q, word, unit)
        !! A word of an excluded phrase: pages with it are no worse and no
        !! better, but their texts are looked at.
        type(question_t), intent(inout) :: q
        character(len=*), intent(in) :: word
        integer, intent(out) :: unit
        type(terms_t) :: terms
        integer :: languages(3), n, l, k
        unit = 0
        if (q%units == UNITS_MAX .or. q%terms > TERMS_IN_QUESTION - ROOM) then
            q%is_cut = .true.
            return
        end if
        q%units = q%units + 1
        unit = q%units
        call languages_of(q, languages, n)
        do l = 1, n
            call terms_of_word(word, languages(l), terms)
            do k = 1, terms%count
                if (terms%kind(k) == WHOLE) call add_term(q, terms%text(k) (:terms%n(k)), unit, 0.0_real32, .false., &
                    analysis_of(languages(l)))
            end do
        end do
    end subroutine add_unsought

end module fortsearch_question
