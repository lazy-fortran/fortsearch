module fortsearch_pairs
    !! Which words stand side by side in a page, as a filter of bits (Bloom
    !! 1970). Two bits are set for each pair of terms of neighbouring words. A
    !! page without the pair has both of them by chance once in seven times.
    use iso_fortran_env, only: int8, int64
    use fortsearch_bytes, only: bytes_t, add_byte, reserve
    use fortsearch_hash, only: mixed, LOW
    use fortsearch_keys, only: key_of, key_number
    use fortsearch_question
    use fortsearch_terms, only: TERMS_MAX
    implicit none
    private
    public :: pairs_clear, pairs_end, pairs_word, pairs_filter, filter_bytes, wanted_pairs, may_have

    integer, parameter :: PAIRS_FOR_BYTE = 2                   ! at most
    integer, parameter, public :: FILTER_LEVELS = 100          ! more than any page needs

    type, public :: linked_t
        !! A term of a word.
        integer(int64) :: key = 0
        integer(int8) :: place = 0                             ! from 0, or -1 for the whole word
    end type linked_t

    type, public :: pairs_t
        !! The pairs of a page.
        private
        integer :: n = 0, before = 0
        integer(int64), allocatable :: pair(:)
        integer(int64) :: tail(TERMS_MAX) = 0                   ! terms of the last word that the next one may follow
        integer(int64), allocatable :: seen(:)
    end type pairs_t

    type, public :: wanted_pairs_t
        !! Pairs of the phrases. One of pair(first(k):first(k + 1) - 1) is needed for each k.
        integer :: n = 0
        integer, allocatable :: first(:)
        integer(int64), allocatable :: pair(:)
    end type wanted_pairs_t

contains

    subroutine pairs_clear(p)
        type(pairs_t), intent(inout) :: p
        p%n = 0
        p%before = 0
        if (.not. allocated(p%pair)) allocate (p%pair(4096))
    end subroutine pairs_clear

    pure subroutine pairs_end(p)
        !! The next word follows none.
        type(pairs_t), intent(inout) :: p
        p%before = 0
    end subroutine pairs_end

    pure integer(int64) function pair_of(first, second)
        !! By the numbers of the keys.
        integer(int64), intent(in) :: first, second
        pair_of = mixed(mixed(ieor(mixed(mixed(first)), second)))
    end function pair_of

    subroutine pairs_word(p, term, places)
        !! The next word of a field, with its terms. The parts of a compound or
        !! a name are neighbours as well.
        type(pairs_t), intent(inout) :: p
        type(linked_t), intent(in) :: term(:)
        integer, intent(in) :: places
        integer(int64), allocatable :: grown(:)
        integer :: k, j
        if (p%n + size(term) * (p%before + size(term)) > size(p%pair)) then
            allocate (grown(2 * (p%n + size(term) * (p%before + size(term)))))
            grown(:p%n) = p%pair(:p%n)
            call move_alloc(grown, p%pair)
        end if
        do k = 1, size(term)
            if (term(k)%place > 0) then
                do j = 1, size(term)
                    if (term(j)%place /= term(k)%place - 1) cycle
                    p%n = p%n + 1
                    p%pair(p%n) = pair_of(term(j)%key, term(k)%key)
                end do
            else
                do j = 1, p%before
                    p%pair(p%n + j) = pair_of(p%tail(j), term(k)%key)
                end do
                p%n = p%n + p%before
            end if
        end do
        p%before = 0
        do k = 1, size(term)
            if (term(k)%place >= 0 .and. term(k)%place /= places - 1) cycle
            p%before = p%before + 1
            p%tail(p%before) = term(k)%key
        end do
    end subroutine pairs_word

    pure integer(int64) function filter_bytes(level) result(n)
        !! Four levels for each doubling, from 2 bytes on. Level 0 is for a page without pairs.
        integer, intent(in) :: level
        integer, parameter :: STEP(0:3) = [16, 19, 23, 27]
        n = 0
        if (level > 0) n = shiftr(shiftl(int(STEP(mod(level - 1, 4)), int64), (level - 1) / 4), 3)
    end function filter_bytes

    subroutine pairs_filter(p, a)
        !! Appends a byte with the level and the filter.
        type(pairs_t), intent(inout) :: p
        type(bytes_t), intent(inout) :: a
        integer(int64) :: n, place(2)
        integer :: level, k, j
        n = different(p)
        level = 0
        do while (PAIRS_FOR_BYTE * filter_bytes(level) < n)
            level = level + 1
        end do
        call add_byte(a, level)
        n = filter_bytes(level)
        call reserve(a, n)
        a%b(a%n + 1:a%n + n) = 0
        do k = 1, p%n
            place = places_of(p%pair(k), n)
            do j = 1, 2
                associate (byte => a%b(a%n + 1 + shiftr(place(j), 3)))
                    byte = ibset(byte, int(iand(place(j), 7_int64)))
                end associate
            end do
        end do
        a%n = a%n + n
    end subroutine pairs_filter

    integer(int64) function different(p) result(n)
        !! About how many different pairs there are. A few are taken for repeated ones.
        type(pairs_t), intent(inout) :: p
        integer(int64) :: words, bit, word
        integer :: k
        words = 1
        do while (8 * words < p%n)
            words = 2 * words
        end do
        if (allocated(p%seen)) then
            if (size(p%seen) < words) deallocate (p%seen)
        end if
        if (.not. allocated(p%seen)) allocate (p%seen(words))
        p%seen(:words) = 0
        n = 0
        do k = 1, p%n
            bit = iand(p%pair(k), 64 * words - 1)
            word = shiftr(bit, 6) + 1
            if (btest(p%seen(word), iand(bit, 63_int64))) cycle
            p%seen(word) = ibset(p%seen(word), iand(bit, 63_int64))
            n = n + 1
        end do
    end function different

    pure function places_of(pair, bytes) result(place)
        !! The bits of a pair in a filter, from 0.
        integer(int64), intent(in) :: pair, bytes
        integer(int64) :: place(2)
        place(1) = shiftr(iand(pair, LOW) * (8 * bytes), 32)
        place(2) = shiftr(ibits(pair, 32, 31) * (8 * bytes), 31)
    end function places_of

    ! --- questions ------------------------------------------------------------

    subroutine wanted_pairs(q, analysis, wanted)
        !! For the phrases that a page must have, in the languages with this
        !! analysis: a page only has the terms of its own one, and plain ones.
        type(question_t), intent(in) :: q
        integer, intent(in) :: analysis
        type(wanted_pairs_t), intent(out) :: wanted
        integer :: p, j, s, t, pass, n
        do pass = 1, 2
            n = 0
            wanted%n = 0
            do p = 1, q%phrases
                if (q%phrase(p)%role /= REQUIRED_GROUP) cycle
                do j = 1, q%phrase(p)%n - 1
                    wanted%n = wanted%n + 1
                    if (pass == 2) wanted%first(wanted%n) = n + 1
                    do s = 1, q%terms
                        if (q%term(s)%unit /= q%phrase(p)%unit(j) .or. .not. q%term(s)%is_of(analysis)) cycle
                        do t = 1, q%terms
                            if (q%term(t)%unit /= q%phrase(p)%unit(j + 1) .or. .not. q%term(t)%is_of(analysis)) cycle
                            n = n + 1
                            if (pass == 2) wanted%pair(n) = pair_of(term_key(q%term(s)), term_key(q%term(t)))
                        end do
                    end do
                end do
            end do
            if (pass == 1) allocate (wanted%first(wanted%n + 1), wanted%pair(n))
        end do
        wanted%first(wanted%n + 1) = n + 1
    end subroutine wanted_pairs

    pure integer(int64) function term_key(term)
        type(question_term_t), intent(in) :: term
        term_key = key_number(key_of(term%text(:term%n)))
    end function term_key

    pure logical function may_have(filter, wanted)
        !! False only for a page without one of the phrases.
        integer(int8), intent(in), contiguous :: filter(:)
        type(wanted_pairs_t), intent(in) :: wanted
        integer(int64) :: place(2)
        integer :: k, j
        may_have = wanted%n == 0
        if (size(filter) == 0) return
        do k = 1, wanted%n
            may_have = .false.
            do j = wanted%first(k), wanted%first(k + 1) - 1
                place = places_of(wanted%pair(j), size(filter, kind=int64))
                may_have = btest(filter(shiftr(place(1), 3) + 1), int(iand(place(1), 7_int64))) .and. &
                    btest(filter(shiftr(place(2), 3) + 1), int(iand(place(2), 7_int64)))
                if (may_have) exit
            end do
            if (.not. may_have) return
        end do
    end function may_have

end module fortsearch_pairs
