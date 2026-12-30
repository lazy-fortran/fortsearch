module fortsearch_compounds
    !! Parts of German compounds, such as Dampfschifffahrt: Dampf, Schiff, Fahrt.
    use fortsearch_german_words, only: GERMAN_WORDS, WORD_LENGTH
    implicit none
    private
    public :: split_compound

    integer, parameter, public :: PARTS_MAX = 6
    integer, parameter :: SHORTEST_COMPOUND = 7, SHORTEST_PART = 3
    integer, parameter :: SHORTEST_FOREIGN = 4, SHORTEST_HEAD = 6      ! a part that is not in the list and the one behind it
    character(len=*), parameter :: LINKS(7) = [character(len=2) :: '', 's', 'n', 'es', 'en', 'er', 'e']
    character(len=*), parameter :: ENDINGS(12) = [character(len=5) :: '', 'e', 'n', 's', 'en', 'er', 'es', 'em', 'ern', &
        'in', 'nen', 'innen']

contains

    pure subroutine split_compound(word, parts, n)
        !! The basic forms of the `n` parts of a word of small letters without
        !! dots and sharp s. 0 if it is none. Either all parts are in the list,
        !! or all but the first.
        character(len=*), intent(in) :: word
        character(len=*), intent(out) :: parts(PARTS_MAX)
        integer, intent(out) :: n
        integer :: l, k
        n = 0
        parts = ''
        if (len(word) < SHORTEST_COMPOUND) return
        if (known(word, ENDINGS) > 0) return
        call split_rest(word, 1, parts, n)
        if (n > 0) return
        do l = len(word) - SHORTEST_FOREIGN, SHORTEST_HEAD, -1
            k = known(word(len(word) - l + 1:), ENDINGS)
            if (k == 0) cycle
            parts(1) = word(:len(word) - l)
            parts(2) = GERMAN_WORDS(k)
            n = 2
            return
        end do
    end subroutine split_compound

    pure recursive subroutine split_rest(rest, place, parts, n)
        !! The part at `place` and those behind it, long ones first. `n` is
        !! their number altogether, or 0 if something remains.
        character(len=*), intent(in) :: rest
        integer, intent(in) :: place
        character(len=*), intent(inout) :: parts(PARTS_MAX)
        integer, intent(out) :: n
        integer :: k, l
        n = 0
        k = known(rest, ENDINGS)
        if (k > 0) then
            parts(place) = GERMAN_WORDS(k)
            n = place
            return
        end if
        if (place == PARTS_MAX) return
        do l = min(len(rest) - SHORTEST_PART, WORD_LENGTH + 2), SHORTEST_PART, -1
            k = known(rest(:l), LINKS)
            if (k == 0) cycle
            call split_rest(rest(l + 1:), place + 1, parts, n)
            if (n == 0) cycle
            parts(place) = GERMAN_WORDS(k)
            return
        end do
    end subroutine split_rest

    pure integer function known(text, suffixes) result(place)
        !! Place of the word in the list that gives `text` with one of the
        !! suffixes, or by losing its last e, as in Schulhaus. 0 if there is none.
        character(len=*), intent(in) :: text, suffixes(:)
        integer :: k, l, m
        place = 0
        do k = 1, size(suffixes)
            l = len_trim(suffixes(k))
            m = len(text) - l
            if (m < SHORTEST_PART) cycle
            if (text(m + 1:) /= suffixes(k) (:l)) cycle
            place = place_of(text(:m))
            if (place > 0) return
        end do
        if (len(text) > SHORTEST_PART) place = place_of(text//'e')
    end function known

    pure integer function place_of(word) result(place)
        character(len=*), intent(in) :: word
        integer :: low, high
        place = 0
        if (len(word) > WORD_LENGTH) return
        low = 1
        high = size(GERMAN_WORDS)
        do while (low <= high)
            place = (low + high) / 2
            if (GERMAN_WORDS(place) == word) return
            if (llt(GERMAN_WORDS(place), word)) then
                low = place + 1
            else
                high = place - 1
            end if
        end do
        place = 0
    end function place_of

end module fortsearch_compounds
