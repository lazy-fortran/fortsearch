module fortsearch_compounds
    !! Parts of German compounds, such as Dampfschifffahrt: Dampf, Schiff, Fahrt.
    use fortsearch_german_words, only: GERMAN_WORDS, WORD_LENGTH
    implicit none
    private
    public :: split_compound

    integer, parameter, public :: PARTS_MAX = 6
    integer, parameter :: LONGEST_COMPOUND = 128                       ! longer ones stay whole
    integer, parameter :: SHORTEST_COMPOUND = 7, SHORTEST_PART = 3
    integer, parameter :: SHORTEST_FOREIGN = 4, SHORTEST_HEAD = 6      ! a part that is not in the list and the one behind it
    character(len=*), parameter :: LINKS(7) = [character(len=2) :: '', 's', 'n', 'es', 'en', 'er', 'e']
    character(len=*), parameter :: ENDINGS(12) = [character(len=5) :: '', 'e', 'n', 's', 'en', 'er', 'es', 'em', 'ern', &
        'in', 'nen', 'innen']
    integer, parameter :: LINK_LENGTH(7) = len_trim(LINKS), ENDING_LENGTH(12) = len_trim(ENDINGS)

    type :: lookup_t
        !! The words of the list that begin with the letters from i to i + l - 1
        !! are those from low(l, i) to high(l, i).
        logical :: is_known(LONGEST_COMPOUND) = .false.
        integer :: low(WORD_LENGTH, LONGEST_COMPOUND), high(WORD_LENGTH, LONGEST_COMPOUND)
    end type lookup_t

contains

    pure subroutine split_compound(word, parts, n)
        !! The basic forms of the `n` parts of a word of small letters without
        !! dots and sharp s. 0 if it is none. Either all parts are in the list,
        !! or all but the first.
        character(len=*), intent(in) :: word
        character(len=*), intent(out) :: parts(PARTS_MAX)
        integer, intent(out) :: n
        type(lookup_t) :: lookup
        integer :: l, k
        n = 0
        parts = ''
        if (len(word) < SHORTEST_COMPOUND .or. len(word) > LONGEST_COMPOUND) return
        call find_known(lookup, word, 1, len(word), ENDINGS, ENDING_LENGTH, k)
        if (k > 0) return
        call split_rest(lookup, word, 1, 1, parts, n)
        if (n > 0) return
        do l = len(word) - SHORTEST_FOREIGN, SHORTEST_HEAD, -1
            call find_known(lookup, word, len(word) - l + 1, len(word), ENDINGS, ENDING_LENGTH, k)
            if (k == 0) cycle
            parts(1) = word(:len(word) - l)
            parts(2) = GERMAN_WORDS(k)
            n = 2
            return
        end do
    end subroutine split_compound

    pure recursive subroutine split_rest(lookup, word, first, place, parts, n)
        !! The part at `place`, which begins with the letter `first`, and those
        !! behind it, long ones first. `n` is their number altogether, or 0 if
        !! something remains.
        type(lookup_t), intent(inout) :: lookup
        character(len=*), intent(in) :: word
        integer, intent(in) :: first, place
        character(len=*), intent(inout) :: parts(PARTS_MAX)
        integer, intent(out) :: n
        integer :: k, l
        n = 0
        call find_known(lookup, word, first, len(word), ENDINGS, ENDING_LENGTH, k)
        if (k > 0) then
            parts(place) = GERMAN_WORDS(k)
            n = place
            return
        end if
        if (place == PARTS_MAX) return
        do l = min(len(word) - first + 1 - SHORTEST_PART, WORD_LENGTH + 2), SHORTEST_PART, -1
            call find_known(lookup, word, first, first + l - 1, LINKS, LINK_LENGTH, k)
            if (k == 0) cycle
            call split_rest(lookup, word, first + l, place + 1, parts, n)
            if (n == 0) cycle
            parts(place) = GERMAN_WORDS(k)
            return
        end do
    end subroutine split_rest

    pure subroutine find_known(lookup, word, first, last, suffixes, length, place)
        !! Place of the word in the list that gives word(first:last) with one of
        !! the suffixes, or by losing its last e, as in Schulhaus. 0 if there is none.
        type(lookup_t), intent(inout) :: lookup
        character(len=*), intent(in) :: word, suffixes(:)
        integer, intent(in) :: first, last, length(:)
        integer, intent(out) :: place
        integer :: k, l, low, high
        if (.not. lookup%is_known(first)) call look_up(lookup, word, first)
        do k = 1, size(suffixes)
            l = last - first + 1 - length(k)
            if (l < SHORTEST_PART .or. l > WORD_LENGTH) cycle
            place = complete_word(lookup%low(l, first), lookup%high(l, first), l)
            if (place == 0) cycle
            if (word(last - length(k) + 1:last) == suffixes(k) (:length(k))) return
        end do
        place = 0
        l = last - first + 1
        if (l <= SHORTEST_PART .or. l >= WORD_LENGTH) return
        low = lookup%low(l, first)
        high = lookup%high(l, first)
        call narrow('e', l + 1, low, high)
        place = complete_word(low, high, l + 1)
    end subroutine find_known

    pure integer function complete_word(low, high, l) result(place)
        !! The word that has only the `l` letters which all from low to high have, or 0.
        integer, intent(in) :: low, high, l
        place = 0
        if (low > high) return
        if (len_trim(GERMAN_WORDS(low)) == l) place = low
    end function complete_word

    pure subroutine look_up(lookup, word, first)
        type(lookup_t), intent(inout) :: lookup
        character(len=*), intent(in) :: word
        integer, intent(in) :: first
        integer :: l, low, high
        lookup%is_known(first) = .true.
        low = 1
        high = size(GERMAN_WORDS)
        do l = 1, WORD_LENGTH
            if (first + l - 1 > len(word)) high = low - 1
            if (low <= high) call narrow(word(first + l - 1:first + l - 1), l, low, high)
            lookup%low(l, first) = low
            lookup%high(l, first) = high
        end do
    end subroutine look_up

    pure subroutine narrow(letter, l, low, high)
        !! Of the words from low to high, which begin alike, those with this letter at place `l`.
        character(len=1), intent(in) :: letter
        integer, intent(in) :: l
        integer, intent(inout) :: low, high
        integer :: begin, behind, middle
        begin = low
        behind = high + 1
        do while (begin < behind)
            middle = (begin + behind) / 2
            if (GERMAN_WORDS(middle) (l:l) < letter) then
                begin = middle + 1
            else
                behind = middle
            end if
        end do
        low = begin
        behind = high + 1
        do while (begin < behind)
            middle = (begin + behind) / 2
            if (GERMAN_WORDS(middle) (l:l) == letter) then
                begin = middle + 1
            else
                behind = middle
            end if
        end do
        high = begin - 1
    end subroutine narrow

end module fortsearch_compounds
