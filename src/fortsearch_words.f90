module fortsearch_words
    !! The words of a text in UTF-8, folded, with their places. Names in
    !! programs, numbers and dates are one word with joints between its parts.
    use fortsearch_unicode, only: is_word_character, is_unspaced, fold_character, encode
    use fortstd_utf8, only: utf8_next
    implicit none
    private
    public :: next_word

    integer, parameter, public :: WORD_MAX = 64            ! bytes. The rest of a longer word is left out
    character(len=1), parameter, public :: JOINT = achar(1)    ! where a capital letter began a part

    integer, parameter :: APOSTROPHE = 39, UMLAUT_DOTS = 776

    type, public :: word_t
        character(len=WORD_MAX) :: text = ''
        integer :: n = 0                      ! bytes of the text, 0 behind the last word
        integer :: first = 0, last = 0        ! the bytes of the original
    end type word_t

    type, public :: words_t
        !! Where the reading of a text stands.
        integer :: next = 1
        logical, private :: is_paired = .false.     ! the next character ended a pair already
    end type words_t

contains

    pure subroutine next_word(text, words, word)
        character(len=*), intent(in) :: text
        type(words_t), intent(inout) :: words
        type(word_t), intent(inout) :: word
        integer :: k, start, cp
        word%n = 0
        do while (words%next <= len(text))
            start = words%next
            k = start
            call code_point(text, k, cp)
            if (cp >= 128) then
                if (is_unspaced(cp)) then
                    call pair(text, words, word)
                    if (word%n > 0) return
                    cycle
                end if
            end if
            if (is_word_character(cp)) then
                call collect(text, words%next, word)
                if (word%n > 0) then
                    word%first = start
                    word%last = words%next - 1
                    return
                end if
            else
                words%next = k
                if (cp == 40 .and. start > 1) then             ! an opening bracket
                    if (text(start - 1:start - 1) == ']') call pass_link(text, words%next)
                end if
            end if
            words%is_paired = .false.
        end do
    end subroutine next_word

    pure subroutine pass_link(text, next)
        !! The address of a link in Markdown, [words](address), has no words of
        !! the text. It ends at its closing bracket or before a space.
        character(len=*), intent(in) :: text
        integer, intent(inout) :: next
        integer :: open
        open = 1
        do while (next <= len(text))
            select case (text(next:next))
            case (:' ')
                return
            case ('(')
                open = open + 1
            case (')')
                open = open - 1
            end select
            next = next + 1
            if (open == 0) return
        end do
    end subroutine pass_link

    pure subroutine code_point(text, k, cp)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: k
        integer, intent(out) :: cp
        cp = iachar(text(k:k))
        if (cp < 128) then
            k = k + 1
        else
            call utf8_next(text, k, cp)
        end if
    end subroutine code_point

    pure subroutine pair(text, words, word)
        !! In a script without spaces each two neighbours are a word, and a
        !! character without neighbours is one.
        character(len=*), intent(in) :: text
        type(words_t), intent(inout) :: words
        type(word_t), intent(inout) :: word
        integer :: k, behind, cp, second
        k = words%next
        call code_point(text, k, cp)
        word%first = words%next
        words%next = k
        behind = k
        second = 0
        if (k <= len(text)) call code_point(text, behind, second)
        if (second >= 128) then
            if (.not. is_unspaced(second)) second = 0
        else
            second = 0
        end if
        if (second == 0 .and. words%is_paired) then
            words%is_paired = .false.
            return
        end if
        call add_folded(word, cp)
        if (second > 0) call add_folded(word, second)
        words%is_paired = second > 0
        word%last = merge(behind, k, second > 0) - 1
    end subroutine pair

    pure subroutine add_folded(word, cp)
        type(word_t), intent(inout) :: word
        integer, intent(in) :: cp
        character(len=4) :: bytes
        integer :: to(3), n, j, l
        if (cp == UMLAUT_DOTS) then
            call add_dots(word)
            return
        end if
        call fold_character(cp, to, n)
        do j = 1, n
            call encode(to(j), bytes, l)
            call add(word, bytes(:l))
        end do
    end subroutine add_folded

    pure subroutine add(word, c)
        type(word_t), intent(inout) :: word
        character(len=*), intent(in) :: c
        if (word%n + len(c) > WORD_MAX) return
        word%text(word%n + 1:word%n + len(c)) = c
        word%n = word%n + len(c)
    end subroutine add

    pure subroutine add_dots(word)
        !! Two dots that follow a, o or u as a character of their own.
        type(word_t), intent(inout) :: word
        character(len=*), parameter :: DOTTED = 'äöü'
        integer :: k
        if (word%n == 0) return
        k = index('aou', word%text(word%n:word%n))
        if (k == 0) return
        word%n = word%n - 1
        call add(word, DOTTED(2 * k - 1:2 * k))
    end subroutine add_dots

    pure subroutine collect(text, next, word)
        !! The word that begins at the byte `next`, which moves behind it.
        character(len=*), intent(in) :: text
        integer, intent(inout) :: next
        type(word_t), intent(inout) :: word
        integer :: k, cp, letters
        letters = 0
        do while (next <= len(text))
            k = next
            call code_point(text, k, cp)
            if (cp < 128) then
                if (is_word_character(cp)) then
                    if (cp <= 90 .and. cp >= 65) then
                        if (begins_part(text, next)) call add(word, JOINT)
                        cp = cp + 32
                    end if
                    call add(word, achar(cp))
                    letters = letters + 1
                else
                    if (.not. joins(text, next, letters)) exit
                    select case (achar(cp))
                    case ('_', "'")
                        call add(word, achar(cp))
                    case ('.', ',')
                        call add(word, '.')
                    end select
                end if
            else if (is_word_character(cp)) then
                if (is_unspaced(cp)) exit
                call add_folded(word, cp)
                letters = letters + 1
            else
                if (cp /= 8217 .or. .not. joins(text, next, letters)) exit
                call add(word, achar(APOSTROPHE))
            end if
            next = k
        end do
        if (letters == 1 .and. word%n == 1) call add_signs(text, next, word)
    end subroutine collect

    pure logical function begins_part(text, k)
        !! Whether a part of a name begins with the capital letter at `k`: File
        !! in readFile, Parser in HTMLParser.
        character(len=*), intent(in) :: text
        integer, intent(in) :: k
        begins_part = .false.
        if (k == 1) return
        select case (text(k - 1:k - 1))
        case ('a':'z', '0':'9')
            begins_part = .true.
        case ('A':'Z')
            if (k < len(text)) begins_part = text(k + 1:k + 1) >= 'a' .and. text(k + 1:k + 1) <= 'z'
        end select
    end function begins_part

    pure logical function joins(text, k, letters)
        !! Whether the sign at `k` stands inside of a word that has `letters` so far.
        character(len=*), intent(in) :: text
        integer, intent(in) :: k, letters
        integer :: j, cp
        logical :: is_digit
        joins = .false.
        if (k == 1) return
        select case (text(k:k))
        case ('.', ',')
            is_digit = text(k - 1:k - 1) >= '0' .and. text(k - 1:k - 1) <= '9'
            if (k < len(text) .and. is_digit) joins = text(k + 1:k + 1) >= '0' .and. text(k + 1:k + 1) <= '9'
            return
        case ('-')                      ! e-mail, x-ray
            if (letters /= 1) return
        case ('_')
            j = k
            do while (j < len(text))
                if (text(j:j) /= '_') exit
                j = j + 1
            end do
            call code_point(text, j, cp)
            joins = is_word_character(cp)
            return
        case ("'")
        case default
            if (iachar(text(k:k)) < 128) return
        end select
        j = k
        call code_point(text, j, cp)
        if (j > len(text)) return
        call code_point(text, j, cp)
        if (cp < 48 .or. (cp >= 48 .and. cp <= 57)) return
        joins = is_word_character(cp)
        if (joins .and. cp >= 128) joins = .not. is_unspaced(cp)
    end function joins

    pure subroutine add_signs(text, next, word)
        !! C++, C#
        character(len=*), intent(in) :: text
        integer, intent(inout) :: next
        type(word_t), intent(inout) :: word
        if (next > len(text)) return
        if (text(next:next) == '#') then
            call add(word, '#')
            next = next + 1
        else if (next < len(text)) then
            if (text(next:next + 1) /= '++') return
            call add(word, '++')
            next = next + 2
        end if
    end subroutine add_signs

end module fortsearch_words
