module fortsearch_unicode
    !! Classes and folding of code points: small letters, no accents, one form
    !! for characters that look alike. The German letters ä, ö, ü and ß stay,
    !! since the stemmer needs them.
    use fortsearch_unicode_tables
    implicit none
    private
    public :: is_word_character, is_unspaced, fold_character, encode

contains

    pure logical function is_word_character(cp)
        !! Letters, digits, marks, and invisible characters inside of words.
        integer, intent(in) :: cp
        integer :: k
        if (cp < 128) then
            is_word_character = (cp >= 97 .and. cp <= 122) .or. (cp >= 48 .and. cp <= 57) .or. (cp >= 65 .and. cp <= 90)
            return
        end if
        k = last_not_above(WORD_FIRST, cp)
        is_word_character = .false.
        if (k > 0) is_word_character = cp <= WORD_LAST(k)
    end function is_word_character

    pure logical function is_unspaced(cp)
        !! Whether the script has no spaces between words. Hangul counts as such.
        integer, intent(in) :: cp
        integer :: k
        is_unspaced = .false.
        if (cp < UNSPACED_FIRST(1)) return
        k = last_not_above(UNSPACED_FIRST, cp)
        if (k > 0) is_unspaced = cp <= UNSPACED_LAST(k)
    end function is_unspaced

    pure subroutine fold_character(cp, to, n)
        !! The `n` code points, 0 to 3, that stand for `cp`.
        integer, intent(in) :: cp
        integer, intent(out) :: to(3), n
        integer :: k
        to = [cp, 0, 0]
        n = 1
        if (cp < 128) then
            if (cp >= 65 .and. cp <= 90) to(1) = cp + 32
            return
        end if
        k = last_not_above(MANY_FROM, cp)
        if (k > 0) then
            if (MANY_FROM(k) == cp) then
                to = [MANY_TO1(k), MANY_TO2(k), MANY_TO3(k)]
                n = count(to > 0)
                return
            end if
        end if
        k = last_not_above(RUN_FIRST, cp)
        if (k == 0) return
        if (cp > RUN_LAST(k)) return
        if (mod(cp - RUN_FIRST(k), RUN_STEP(k)) == 0) to(1) = cp + RUN_MOVE(k)
    end subroutine fold_character

    pure subroutine encode(cp, bytes, n)
        !! The `n` bytes of `cp` in UTF-8.
        integer, intent(in) :: cp
        character(len=4), intent(out) :: bytes
        integer, intent(out) :: n
        integer :: k, rest
        bytes = ''
        if (cp < 128) then
            bytes(1:1) = achar(cp)
            n = 1
            return
        end if
        n = merge(2, merge(3, 4, cp < 65536), cp < 2048)
        rest = cp
        do k = n, 2, -1
            bytes(k:k) = char(ior(128, iand(rest, 63)))
            rest = shiftr(rest, 6)
        end do
        bytes(1:1) = char(ior(iand(shiftl(-1, 8 - n), 255), rest))
    end subroutine encode

    pure integer function last_not_above(sorted, value) result(low)
        !! Place of the last element that is not above `value`, 0 if there is none.
        integer, intent(in) :: sorted(:), value
        integer :: high, middle
        low = 0
        high = size(sorted) + 1
        do while (high - low > 1)
            middle = (low + high) / 2
            if (sorted(middle) <= value) then
                low = middle
            else
                high = middle
            end if
        end do
    end function last_not_above

end module fortsearch_unicode
