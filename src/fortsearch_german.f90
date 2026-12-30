module fortsearch_german
    !! The German stemmer of Snowball 3.2, snowballstem.org. The letters
    !! ä, ö, ü and ß are one byte each here, as in Latin-1.
    implicit none
    private
    public :: stem_german, join_plural

    character(len=1), parameter, public :: A_UMLAUT = char(228), O_UMLAUT = char(246), U_UMLAUT = char(252), &
        SHARP_S = char(223)
    character(len=*), parameter :: VOWELS = 'aeiouy'//A_UMLAUT//O_UMLAUT//U_UMLAUT

contains

    pure subroutine stem_german(w, n)
        !! Shortens the word `w(1:n)` of small letters. `w` needs room for 2 n
        !! letters. An `u` or `y` between vowels is a capital letter meanwhile.
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        integer :: p1, p2, k
        call prepare(w, n)
        call regions(w(1:n), p1, p2)
        call first_suffix(w(1:n), n, p1)
        call second_suffix(w(1:n), n, p1)
        call third_suffix(w(1:n), n, p1, p2)
        call apostrophe(w(1:n), n)
        do k = 1, n
            select case (w(k:k))
            case ('Y')
                w(k:k) = 'y'
            case ('U', U_UMLAUT)
                w(k:k) = 'u'
            case (A_UMLAUT)
                w(k:k) = 'a'
            case (O_UMLAUT)
                w(k:k) = 'o'
            end select
        end do
    end subroutine stem_german

    pure subroutine join_plural(w, n)
        !! Autos, Kameras and Handys are forms of Auto, Kamera and Handy, which
        !! Snowball leaves apart. Words like kostenlos keep their s.
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        if (n < 5) return
        if (w(n:n) == 's' .and. index('aoy', w(n - 1:n - 1)) > 0 .and. .not. ends(w(1:n), 'los')) n = n - 1
    end subroutine join_plural

    pure subroutine prepare(w, n)
        character(len=*), intent(inout) :: w
        integer, intent(inout) :: n
        character(len=len(w)) :: from
        integer :: k, m
        k = 1
        do while (k + 2 <= n)
            if (w(k + 1:k + 1) /= 'u' .and. w(k + 1:k + 1) /= 'y') then
                k = k + 1
            else if (is_vowel(w(k:k)) .and. is_vowel(w(k + 2:k + 2))) then
                w(k + 1:k + 1) = merge('U', 'Y', w(k + 1:k + 1) == 'u')
                k = k + 3
            else
                k = k + 1
            end if
        end do
        from(1:n) = w(1:n)
        k = 1
        m = 0
        do while (k <= n)
            m = m + 1
            w(m:m) = from(k:k)
            if (from(k:k) == SHARP_S) then
                w(m:m + 1) = 'ss'
                m = m + 1
            else if (index('aouq', from(k:k)) > 0 .and. k < n) then
                select case (from(k:k + 1))
                case ('ae')
                    w(m:m) = A_UMLAUT
                    k = k + 1
                case ('oe')
                    w(m:m) = O_UMLAUT
                    k = k + 1
                case ('ue')
                    w(m:m) = U_UMLAUT
                    k = k + 1
                case ('qu')
                    w(m:m + 1) = 'qu'
                    m = m + 1
                    k = k + 1
                end select
            end if
            k = k + 1
        end do
        n = m
    end subroutine prepare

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
        character(len=*), intent(in) :: w
        integer, intent(out) :: p1, p2
        p1 = len(w)
        p2 = len(w)
        if (len(w) < 3) return
        p1 = behind_syllable(w, 0)
        p2 = behind_syllable(w, p1)
        p1 = max(p1, 3)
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

    pure integer function longest(w, suffixes) result(l)
        !! Length of the longest of the suffixes at the end of `w`.
        character(len=*), intent(in) :: w, suffixes(:)
        integer :: k, m
        l = 0
        do k = 1, size(suffixes)
            m = len_trim(suffixes(k))
            if (m <= l) cycle
            if (ends(w, suffixes(k) (1:m))) l = m
        end do
    end function longest

    pure subroutine first_suffix(w, n, p1)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1
        integer :: m
        m = n - longest(w, [character(len=7) :: 'em', 'ern', 'er', 'erin', 'erinnen', 'e', 'en', 'es', 's', 'ln', 'lns'])
        if (m == n .or. m < p1) return
        select case (w(m + 1:n))
        case ('em')
            if (ends(w(1:m), 'syst')) return
        case ('e', 'en', 'es')
            if (ends(w(1:m), 'niss')) m = m - 1
        case ('s')
            if (index('bdfghklmnrt', w(m:m)) == 0) return
        case ('ln', 'lns')
            m = m + 1
        end select
        n = m
    end subroutine first_suffix

    pure subroutine second_suffix(w, n, p1)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1
        integer :: m
        m = n - longest(w, [character(len=3) :: 'en', 'er', 'est', 'st', 'et'])
        if (m == n .or. m < p1) return
        select case (w(m + 1:n))
        case ('st')
            if (m < 4 .or. index('bdfghklmnt', w(m:m)) == 0) return
        case ('et')
            if (index('dfgklmnrstUz'//A_UMLAUT, w(m:m)) == 0) return
            if (longest(w(1:m), [character(len=6) :: 'geordn', 'intern', 'plan', 'tick', 'tr']) > 0) return
        end select
        n = m
    end subroutine second_suffix

    pure subroutine third_suffix(w, n, p1, p2)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer, intent(in) :: p1, p2
        integer :: m, l
        m = n - longest(w, [character(len=4) :: 'end', 'ung', 'ig', 'ik', 'isch', 'lich', 'heit', 'keit'])
        if (m == n .or. m < p2 .or. m < 1) return
        select case (w(m + 1:n))
        case ('end', 'ung')
            if (ends(w(1:m), 'ig') .and. m - 2 >= p2 .and. .not. ends(w(1:m), 'eig')) m = m - 2
        case ('ig', 'ik', 'isch')
            if (w(m:m) == 'e') return
        case ('lich', 'heit')
            if ((ends(w(1:m), 'er') .or. ends(w(1:m), 'en')) .and. m - 2 >= p1) m = m - 2
        case ('keit')
            l = longest(w(1:m), [character(len=4) :: 'lich', 'ig'])
            if (m - l >= p2) m = m - l
        end select
        n = m
    end subroutine third_suffix

    pure subroutine apostrophe(w, n)
        character(len=*), intent(in) :: w
        integer, intent(inout) :: n
        integer :: l
        l = longest(w, [character(len=4) :: "'s", "'sch", "'"])
        if (l > 0 .and. n - l >= 2) n = n - l
    end subroutine apostrophe

end module fortsearch_german
