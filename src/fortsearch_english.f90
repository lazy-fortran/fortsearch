module fortsearch_english
    !! The English stemmer of Snowball 3.2 (Porter 2), snowballstem.org.
    implicit none
    private
    public :: stem_english

    character(len=*), parameter :: VOWELS = 'aeiouy'

contains

    pure subroutine stem_english(w, n)
        !! Shortens the word `w(1:n)` of small letters, digits and apostrophes.
        !! A `y` that is a consonant is a `Y` meanwhile.
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer :: p1, p2, k
        logical :: done
        call exceptions(w, n, done)
        if (done .or. n < 3) return
        if (w(1:1) == "'") then
            w(1:n - 1) = w(2:n)
            n = n - 1
        end if
        if (n > 0) then
            if (w(1:1) == 'y') w(1:1) = 'Y'
        end if
        do k = 2, n
            if (w(k:k) == 'y' .and. is_vowel(w(k - 1:k - 1))) w(k:k) = 'Y'
        end do
        call regions(w(1:n), p1, p2)
        call step_1a(w, n)
        call step_1b(w, n, p1)
        call step_1c(w, n)
        call step_2(w, n, p1)
        call step_3(w, n, p1, p2)
        call step_4(w, n, p2)
        call step_5(w, n, p1, p2)
        do k = 1, n
            if (w(k:k) == 'Y') w(k:k) = 'y'
        end do
    end subroutine stem_english

    pure subroutine exceptions(w, n, done)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        logical, intent(out) :: done
        done = .true.
        select case (w(1:n))
        case ('skis')
            n = 3
        case ('skies')
            w(3:3) = 'y'
            n = 3
        case ('idly')
            n = 3
        case ('gently')
            n = 5
        case ('singly')
            n = 5
        case ('ugly', 'early', 'only')
            w(n:n) = 'i'
        case ('sky', 'news', 'howe', 'atlas', 'cosmos', 'bias', 'andes')
        case default
            done = .false.
        end select
    end subroutine exceptions

    pure logical function is_vowel(c)
        character(len=1), intent(in) :: c
        is_vowel = index(VOWELS, c) > 0
    end function is_vowel

    pure logical function ends(w, suffix)
        character(len=*), intent(in) :: w, suffix
        ends = .false.
        if (len(w) >= len(suffix)) ends = w(len(w) - len(suffix) + 1:) == suffix
    end function ends

    pure subroutine regions(w, p1, p2)
        !! The parts of the word in which suffixes count start behind `p1` and `p2`.
        character(len=*), intent(in) :: w
        integer, intent(out) :: p1, p2
        character(len=*), parameter :: STARTS(9) = [character(len=7) :: 'gener', 'commun', 'arsen', 'past', 'univers', &
            'later', 'emerg', 'organ', 'inter']
        integer :: k, l
        p1 = 0
        do k = 1, size(STARTS)
            l = len_trim(STARTS(k))
            if (len(w) < l) cycle
            if (w(1:l) == STARTS(k) (1:l)) p1 = l
        end do
        if (p1 == 0) p1 = behind_syllable(w, 0)
        p2 = behind_syllable(w, p1)
    end subroutine regions

    pure integer function behind_syllable(w, start) result(k)
        !! Place of the first consonant behind the first vowel behind `start`.
        character(len=*), intent(in) :: w
        integer, intent(in) :: start
        k = start + 1
        do while (k <= len(w))
            if (is_vowel(w(k:k))) exit
            k = k + 1
        end do
        k = k + 1
        do while (k <= len(w))
            if (.not. is_vowel(w(k:k))) return
            k = k + 1
        end do
        k = len(w)
    end function behind_syllable

    pure logical function ends_short(w)
        !! Whether the word ends in a short syllable.
        character(len=*), intent(in) :: w
        integer :: n
        n = len(w)
        ends_short = ends(w, 'past')
        if (n < 2 .or. ends_short) return
        if (is_vowel(w(n:n)) .or. .not. is_vowel(w(n - 1:n - 1))) return
        if (n == 2) then
            ends_short = .true.
        else
            ends_short = index('wxY', w(n:n)) == 0 .and. .not. is_vowel(w(n - 2:n - 2))
        end if
    end function ends_short

    pure logical function has_vowel(w)
        character(len=*), intent(in) :: w
        has_vowel = scan(w, VOWELS) > 0
    end function has_vowel

    pure subroutine step_1a(w, n)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        if (ends(w(1:n), "'s'")) then
            n = n - 3
        else if (ends(w(1:n), "'s")) then
            n = n - 2
        else if (ends(w(1:n), "'")) then
            n = n - 1
        end if
        if (ends(w(1:n), 'sses')) then
            n = n - 2
        else if (ends(w(1:n), 'ied') .or. ends(w(1:n), 'ies')) then
            n = merge(n - 2, n - 1, n > 4)
        else if (ends(w(1:n), 'us') .or. ends(w(1:n), 'ss')) then
            return
        else if (ends(w(1:n), 's')) then
            if (n > 2) then
                if (has_vowel(w(1:n - 2))) n = n - 1
            end if
        end if
    end subroutine step_1a

    pure subroutine step_1b(w, n, p1)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1
        integer :: l
        if (ends(w(1:n), 'eedly') .or. ends(w(1:n), 'eed')) then
            l = merge(5, 3, ends(w(1:n), 'eedly'))
            if (n - l < p1) return
            if (w(1:n - l) /= 'proc' .and. w(1:n - l) /= 'exc' .and. w(1:n - l) /= 'succ') n = n - l + 2
            return
        end if
        l = 0
        if (ends(w(1:n), 'ed')) l = 2
        if (ends(w(1:n), 'ing')) l = 3
        if (ends(w(1:n), 'edly')) l = 4
        if (ends(w(1:n), 'ingly')) l = 5
        if (l == 0) return
        if (l == 3) then
            if (n == 5 .and. ends(w(1:2), 'y')) then
                if (.not. is_vowel(w(1:1))) then
                    w(2:3) = 'ie'
                    n = 3
                    return
                end if
            end if
            select case (w(1:n - 3))
            case ('inn', 'out', 'cann', 'herr', 'earr', 'even')
                return
            end select
        end if
        if (.not. has_vowel(w(1:n - l))) return
        n = n - l
        call mend(w, n, p1)
    end subroutine step_1b

    pure subroutine mend(w, n, p1)
        !! What was in front of `ed` or `ing` becomes a word again.
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1
        if (ends(w(1:n), 'at') .or. ends(w(1:n), 'bl') .or. ends(w(1:n), 'iz')) then
            w(n + 1:n + 1) = 'e'
            n = n + 1
            return
        end if
        if (n >= 2) then
            if (w(n:n) == w(n - 1:n - 1) .and. index('bdfgmnprt', w(n:n)) > 0) then
                if (n == 3 .and. index('aeo', w(1:1)) > 0) return
                n = n - 1
                return
            end if
        end if
        if (n == p1 .and. ends_short(w(1:n))) then
            w(n + 1:n + 1) = 'e'
            n = n + 1
        end if
    end subroutine mend

    pure subroutine step_1c(w, n)
        character(len=*), intent(inout) :: w
        integer, intent(in) :: n
        if (n < 3) return
        if (index('yY', w(n:n)) > 0 .and. .not. is_vowel(w(n - 1:n - 1))) w(n:n) = 'i'
    end subroutine step_1c

    pure subroutine longest(w, suffixes, k, l)
        !! The longest of the suffixes at the end of `w` and its length, or 0.
        character(len=*), intent(in) :: w, suffixes(:)
        integer, intent(out) :: k, l
        integer :: j, m
        k = 0
        l = 0
        do j = 1, size(suffixes)
            m = len_trim(suffixes(j))
            if (m <= l) cycle
            if (.not. ends(w, suffixes(j) (1:m))) cycle
            k = j
            l = m
        end do
    end subroutine longest

    pure subroutine replace(w, n, l, by)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: l
        character(len=*), intent(in) :: by
        integer :: m
        m = len_trim(by)
        if (m > 0) w(n - l + 1:n - l + m) = by(1:m)
        n = n - l + m
    end subroutine replace

    pure subroutine step_2(w, n, p1)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1
        character(len=*), parameter :: FROM(25) = [character(len=7) :: 'tional', 'enci', 'anci', 'abli', 'entli', 'izer', &
            'ization', 'ational', 'ation', 'ator', 'alism', 'aliti', 'alli', 'fulness', 'ousli', 'ousness', 'iveness', &
            'iviti', 'biliti', 'bli', 'ogist', 'ogi', 'fulli', 'lessli', 'li']
        character(len=*), parameter :: TO(25) = [character(len=4) :: 'tion', 'ence', 'ance', 'able', 'ent', 'ize', &
            'ize', 'ate', 'ate', 'ate', 'al', 'al', 'al', 'ful', 'ous', 'ous', 'ive', &
            'ive', 'ble', 'ble', 'og', 'og', 'ful', 'less', '']
        integer :: k, l
        call longest(w(1:n), FROM, k, l)
        if (k == 0 .or. n - l < p1 .or. n - l < 1) return
        if (FROM(k) == 'ogi' .and. w(n - l:n - l) /= 'l') return
        if (FROM(k) == 'li' .and. index('cdeghkmnrt', w(n - l:n - l)) == 0) return
        call replace(w, n, l, TO(k))
    end subroutine step_2

    pure subroutine step_3(w, n, p1, p2)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1, p2
        character(len=*), parameter :: FROM(9) = [character(len=7) :: 'tional', 'ational', 'alize', 'icate', 'iciti', &
            'ical', 'ful', 'ness', 'ative']
        character(len=*), parameter :: TO(9) = [character(len=4) :: 'tion', 'ate', 'al', 'ic', 'ic', 'ic', '', '', '']
        integer :: k, l
        call longest(w(1:n), FROM, k, l)
        if (k == 0 .or. n - l < p1) return
        if (FROM(k) == 'ative' .and. n - l < p2) return
        call replace(w, n, l, TO(k))
    end subroutine step_3

    pure subroutine step_4(w, n, p2)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p2
        character(len=*), parameter :: FROM(18) = [character(len=5) :: 'al', 'ance', 'ence', 'er', 'ic', 'able', 'ible', &
            'ant', 'ement', 'ment', 'ent', 'ism', 'ate', 'iti', 'ous', 'ive', 'ize', 'ion']
        integer :: k, l
        call longest(w(1:n), FROM, k, l)
        if (k == 0 .or. n - l < p2 .or. n - l < 1) return
        if (FROM(k) == 'ion' .and. index('st', w(n - l:n - l)) == 0) return
        n = n - l
    end subroutine step_4

    pure subroutine step_5(w, n, p1, p2)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1, p2
        if (n < 2) return
        if (w(n:n) == 'e') then
            if (n - 1 >= p2) then
                n = n - 1
            else if (n - 1 >= p1) then
                if (.not. ends_short(w(1:n - 1))) n = n - 1
            end if
        else if (w(n:n) == 'l') then
            if (n - 1 >= p2 .and. w(n - 1:n - 1) == 'l') n = n - 1
        end if
    end subroutine step_5

end module fortsearch_english
