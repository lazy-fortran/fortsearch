program test_packing
    !! Numbers, dictionaries, columns and sorted texts come back as they were,
    !! and damaged bytes never lead outside of an array.
    use iso_fortran_env, only: int8, int32, int64, real64
    use fortsearch_bytes, only: bytes_t, add_number, add_long, read_number, long_at
    use fortsearch_columns
    use fortsearch_dictionary
    use fortsearch_hash, only: texts_t, texts_clear, number_of
    use fortsearch_keys, only: KEY_BYTES, key_of, key_number
    use fortsearch_lists
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    use fortsearch_terms, only: ANALYSES, analysis_of, OTHER_LANGUAGE
    use fortsearch_pairs
    use fortsearch_question, only: question_t, question_parse
    use fortsearch_postings, only: postings_t, read_pages
    use fortsearch_short
    use fortsearch_sorting, only: sort_texts
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    implicit none
    type(test_suite_t) :: suite
    type(texts_t) :: t
    call test_suite_init(suite, 'packing')
    call check_known_bytes()
    call check_numbers()
    call check_columns()
    call check_dictionary()
    call check_keys()
    call check_short_lists()
    call check_long_list()
    call check_pairs()
    call check_damage()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    integer function random_below(n)
        integer, intent(in) :: n
        real :: x
        call random_number(x)
        random_below = min(int(x * n), n - 1)
    end function random_below

    subroutine check_pairs()
        !! A filter knows all pairs of its page in their order, and takes 12
        !! to 16 % of the others for pairs of the page: two bits have to be set,
        !! each of which is with 1 - exp(-2 * 1.68 / 8) to 1 - exp(-2 * 2 / 8).
        !! With 999 others the count has a deviation of 11.
        type(pairs_t), allocatable :: pairs
        type(bytes_t) :: a
        integer :: k, found, swapped, others
        allocate (pairs)
        call pairs_clear(pairs)
        call pairs_end(pairs)
        do k = 1, 1000
            call pairs_word(pairs, [linked_t(key_number(key_of(word_of(k))), -1_int8)], 1)
        end do
        call pairs_filter(pairs, a)
        call test_assert(suite, a%n - 1 == filter_bytes(int(a%b(1))) .and. a%n > 500 .and. a%n < 600, 'size of a filter')
        found = 0
        swapped = 0
        others = 0
        do k = 1, 999
            call count_if(a%b(2:a%n), k, k + 1, found)
            call count_if(a%b(2:a%n), k + 1, k, swapped)
            call count_if(a%b(2:a%n), k, k + 2, others)
        end do
        call test_assert(suite, found == 999, 'all pairs of the page')
        call test_assert(suite, swapped > 74 .and. swapped < 200, 'a seventh of the pairs in the other order')
        call test_assert(suite, others > 74 .and. others < 200, 'a seventh of other pairs')
        call check_languages()
    end subroutine check_pairs

    subroutine check_languages()
        !! A page has the stems of its language or plain words, never the
        !! stems of another language.
        type(question_t), allocatable :: question
        type(wanted_pairs_t) :: wanted
        integer(int64) :: pair(ANALYSES)
        integer :: k, n(ANALYSES)
        allocate (question)
        call question_parse('"melting houses"', question)
        do k = 1, ANALYSES
            call wanted_pairs(question, k, wanted)
            n(k) = size(wanted%pair)
            pair(k) = wanted%pair(1)
        end do
        call test_assert(suite, n(1) == 4 .and. n(3) == 1, 'melt or melting and hous or houses in English')
        call test_assert(suite, pair(1) /= pair(2) .and. pair(1) /= pair(3), 'melt hous only in English')
    end subroutine check_languages

    subroutine count_if(filter, first, second, n)
        !! Adds 1 if the filter may have the pair of made words.
        integer(int8), intent(in), contiguous :: filter(:)
        integer, intent(in) :: first, second
        integer, intent(inout) :: n
        type(question_t), allocatable :: question
        type(wanted_pairs_t) :: wanted
        allocate (question)
        call question_parse('"'//word_of(first)//' '//word_of(second)//'"', question)
        call wanted_pairs(question, analysis_of(OTHER_LANGUAGE), wanted)
        if (wanted%n == 1 .and. may_have(filter, wanted)) n = n + 1
    end subroutine count_if

    character(len=5) function word_of(number)
        integer, intent(in) :: number
        write (word_of, '(a, i4.4)') 'w', number
    end function word_of

    subroutine check_known_bytes()
        !! Worked out by hand from FORMAT.md.
        type(bytes_t) :: a
        integer(int32) :: values(PACK_MAX)
        values = 1
        values(:8) = [1, 2, 3, 0, 3, 2, 1, 200]
        call pack_numbers(a, values, 32)
        ! Width 2 and one large number. A column has 8 numbers in its word: with m = 4**2 + ... + 4**7 = 21840
        ! these are m + 1 + 4*3, m + 2 + 4*2, m + 3 + 4*1 and m + 0 + 4*0, each less than 2**16.
        call test_assert(suite, a%n == 20, 'length of 32 numbers')
        call test_assert(suite, all(a%b(:18) == int([2, 1, 93, 85, 0, 0, 90, 85, 0, 0, 87, 85, 0, 0, 80, 85, 0, 0], int8)), &
            'words of 32 numbers')
        call test_assert(suite, all(a%b(19:20) == int([7, 50], int8)), 'large number: 200 = 50 * 4 + 0 at place 7')
        a%n = 0
        call add_number(a, 300_int64)
        call test_assert(suite, a%n == 2 .and. a%b(1) == -84_int8 .and. a%b(2) == 2_int8, '300 in 7 bits a byte')
    end subroutine check_known_bytes

    subroutine check_numbers()
        type(bytes_t) :: a
        integer(int32) :: values(PACK_MAX), back(PACK_MAX)
        integer(int64) :: place, number
        integer :: round, n, k, width
        logical :: ok, all_ok
        all_ok = .true.
        do round = 1, 20000
            n = 1 + random_below(PACK_MAX)
            width = random_below(32)
            values = 0
            do k = 1, n
                values(k) = iand(random_below(65536) * 32768 + random_below(32768), shiftr(huge(0), 31 - width))
                if (random_below(20) == 0) values(k) = random_below(huge(0))
            end do
            a%n = 0
            call add_number(a, int(values(1), int64))
            call pack_numbers(a, values, n)
            place = 0
            call read_number(a%b(:a%n), place, number)
            call unpack_numbers(a%b(:a%n), place, back, n, ok)
            all_ok = all_ok .and. ok .and. place == a%n .and. number == values(1) .and. all(back(:n) == values(:n))
        end do
        call test_assert(suite, all_ok, 'random numbers')
        values = 0
        a%n = 0
        call pack_numbers(a, values, PACK_MAX)
        call test_assert(suite, a%n == 2, 'zeros take no room')
        a%n = 0
        call add_long(a, -2_int64)
        call add_long(a, huge(0_int64))
        call test_assert(suite, long_at(a%b, 0_int64) == -2 .and. long_at(a%b, 8_int64) == huge(0_int64), '8 bytes')
    end subroutine check_numbers

    subroutine check_columns()
        type(column_writer_t) :: w
        type(column_t) :: c
        type(bytes_t) :: a
        integer(int64) :: values(1000), group(PACK_MAX), number, found, next, low, high, place
        integer :: k, n
        logical :: ok, all_ok
        values(1) = 1000000000000_int64
        do k = 2, size(values)
            values(k) = values(k - 1) + 1 + random_below(merge(100000, 3, k < 500))
        end do
        do k = 1, size(values)
            call column_add(w, values(k))
        end do
        call add_number(a, 1_int64)
        call column_finish(w, a)
        call column_open(a%b(:a%n), 1_int64, a%n, c, ok)
        call test_assert(suite, ok .and. c%count == 1000 .and. c%groups == 8, 'column')
        all_ok = .true.
        do k = 0, 7
            call column_group(a%b(:a%n), c, int(k, int64), group, ok)
            n = min(PACK_MAX, 1000 - k * PACK_MAX)
            all_ok = all_ok .and. ok .and. all(group(:n) == values(k * PACK_MAX + 1:k * PACK_MAX + n))
            call column_range(a%b(:a%n), c, int(k, int64), low, high, place)
            all_ok = all_ok .and. low == values(k * PACK_MAX + 1) .and. high == values(k * PACK_MAX + n)
        end do
        call test_assert(suite, all_ok, 'groups of a column')
        all_ok = .true.
        do k = 1, 1000
            call column_last_not_above(a%b(:a%n), c, values(k), number, found, next)
            all_ok = all_ok .and. number == k - 1 .and. found == values(k)
            if (k < 1000) all_ok = all_ok .and. next == values(k + 1)
            if (k == 1000) all_ok = all_ok .and. next == -1
            if (k == 1) cycle
            call column_last_not_above(a%b(:a%n), c, values(k) - 1, number, found, next)
            all_ok = all_ok .and. number == k - 2 .and. next == values(k)
        end do
        call column_last_not_above(a%b(:a%n), c, 5_int64, number, found, next)
        call test_assert(suite, all_ok .and. number == -1, 'search in a column')
    end subroutine check_columns

    subroutine make_texts(count)
        integer, intent(in) :: count
        character(len=30) :: text
        integer(int32) :: number
        integer :: k, j, n
        logical :: is_new
        call texts_clear(t)
        do while (t%count < count)
            n = 1 + random_below(merge(30, 6, random_below(2) == 0))
            do j = 1, n
                k = merge(97, 200, random_below(9) > 0)
                text(j:j) = char(k + random_below(3))
            end do
            call number_of(t, text(:n), number, is_new)
        end do
    end subroutine make_texts

    subroutine check_dictionary()
        type(dictionary_writer_t) :: w
        type(dictionary_t) :: d
        type(entry_t) :: entry, step
        type(bytes_t) :: a
        integer(int32), allocatable :: order(:)
        integer(int32) :: number
        integer(int64) :: next
        integer :: k
        logical :: ok, all_ok, is_new
        call make_texts(3000)
        call sort_texts(t, order)
        all_ok = .true.
        do k = 2, size(order)
            all_ok = all_ok .and. before(text(order(k - 1)), text(order(k)))
        end do
        call test_assert(suite, all_ok .and. size(order) == 3000, 'order of texts')
        call number_of(t, text(order(77)), number, is_new)
        call test_assert(suite, number == order(77) .and. .not. is_new, 'number of a known text')
        do k = 1, size(order), 2
            call dictionary_add(w, text(order(k)), 10_int64 * k)
        end do
        call dictionary_finish(w, 99999_int64, a)
        call dictionary_open(a%b(:a%n), 0_int64, a%n, d, ok)
        call test_assert(suite, ok .and. d%count == 1500, 'dictionary')
        all_ok = .true.
        do k = 1, size(order)
            call dictionary_find(a%b(:a%n), d, text(order(k)), entry, next)
            number = k - 1 + mod(k, 2)
            all_ok = all_ok .and. entry%key(:entry%n) == text(order(number)) .and. entry%value == 10 * number
            all_ok = all_ok .and. next == merge(10_int64 * (number + 2), 99999_int64, number + 2 <= size(order))
            if (mod(k, 2) == 0) cycle
            call dictionary_next(a%b(:a%n), d, step, ok)
            all_ok = all_ok .and. ok .and. step%key(:step%n) == text(order(k)) .and. step%value == 10 * k
        end do
        call test_assert(suite, all_ok, 'entries of a dictionary')
        call dictionary_next(a%b(:a%n), d, step, ok)
        call dictionary_find(a%b(:a%n), d, '', entry, next)
        call test_assert(suite, .not. ok .and. entry%number == 0 .and. next == 10, 'both ends of a dictionary')

    end subroutine check_dictionary

    function text(number) result(s)
        integer(int32), intent(in) :: number
        character(len=:), allocatable :: s
        s = t%bytes(t%begin(number):t%begin(number + 1) - 1)
    end function text

    logical function before(a, b)
        character(len=*), intent(in) :: a, b
        integer :: k
        do k = 1, min(len(a), len(b))
            if (a(k:k) == b(k:k)) cycle
            before = ichar(a(k:k)) < ichar(b(k:k))
            return
        end do
        before = len(a) < len(b)
    end function before

    subroutine check_keys()
        !! Similar terms have different keys. With 48 bits by chance two of
        !! these 400000 are the same once in 3500 times.
        type(texts_t) :: keys
        character(len=7) :: digits
        integer(int64) :: next, y
        integer(int32) :: number
        integer :: k
        logical :: is_new, all_new
        all_new = .true.
        call texts_clear(keys)
        do k = 1000000, 1199999
            write (digits, '(i7)') k
            call number_of(keys, key_of(digits), number, is_new)
            all_new = all_new .and. is_new
            call number_of(keys, key_of(digits(4:)//'er'//digits(2:3)//'es'), number, is_new)
            all_new = all_new .and. is_new
        end do
        call test_assert(suite, all_new, 'keys of similar terms')
        ! FORMAT.md for one letter: h = 1 xor 97 = 96, y = 96 * 2097192037, of which 2**29 fits in 375 times.
        y = 96 * 2097192037_int64
        next = ieor(y, y / 536870912)
        call test_assert(suite, key_number(key_of('a')) == next, 'key of a letter')
    end subroutine check_keys

    subroutine check_short_lists()
        !! Terms with 1 to 2047 pages, up to the last page that a file can have.
        type(short_t), allocatable :: s, back
        type(bytes_t) :: a
        character(len=KEY_BYTES) :: key(PACK_MAX)
        integer(int32), allocatable :: page(:, :), impact(:, :)
        integer, parameter :: MANY = LONG_LIST - 1
        integer(int32), allocatable :: one(:), its(:)
        integer :: n(PACK_MAX), k, t
        logical :: ok, all_ok
        allocate (s, back, page(MANY, PACK_MAX), impact(MANY, PACK_MAX))
        do t = 1, PACK_MAX
            write (key(t), '(i6)') 1000 + 999 * t
            n(t) = 1 + random_below(3)
            if (t == 5 .or. t == 77) n(t) = MANY
            do k = 1, n(t)
                page(k, t) = huge(0_int32) - 1 - (n(t) - k) * merge(1, 1000000, t == 5)
                impact(k, t) = 1 + random_below(31)
            end do
            call short_add(s, key(t), page(:n(t), t), impact(:n(t), t))
        end do
        call test_assert(suite, s%is_full .and. s%terms == PACK_MAX, 'full block of short lists')
        call short_write(s, a)
        call short_read(a%b(:a%n), int(huge(0_int32), int64), back, ok)
        all_ok = ok .and. back%terms == PACK_MAX .and. s%terms == 0
        do t = 1, back%terms
            all_ok = all_ok .and. back%key(t) == key_number(key(t)) .and. all(back%page(back%begin(t) + 1:back%begin(t + 1)) == page(:n(t), t)) .and. &
                all(back%impact(back%begin(t) + 1:back%begin(t + 1)) == impact(:n(t), t))
        end do
        call test_assert(suite, all_ok, 'short lists')
        do t = 1, PACK_MAX
            call short_find(a%b(:a%n), int(huge(0_int32), int64), key(t), one, its, ok)
            all_ok = all_ok .and. ok .and. size(one) == n(t)
            if (all_ok) all_ok = all(one == page(:n(t), t)) .and. all(its == impact(:n(t), t))
        end do
        call short_find(a%b(:a%n), int(huge(0_int32), int64), 'abcdef', one, its, ok)
        call test_assert(suite, all_ok .and. ok .and. size(one) == 0, 'one of the short lists')
        call short_find(a%b(:a%n), int(huge(0_int32), int64) - 1, key(9), one, its, ok)
        call test_assert(suite, .not. ok, 'a page of one list behind the last of the file')
        call short_read(a%b(:a%n), int(huge(0_int32), int64) - 1, back, ok)
        call test_assert(suite, .not. ok, 'a page behind the last of the file')
    end subroutine check_short_lists

    subroutine check_long_list()
        !! All blocks of all layers together have every page once with its impact.
        type(list_writer_t), allocatable :: w
        type(blocks_t) :: blocks
        type(postings_t) :: part
        integer(int32) :: impact(0:29999)
        integer(int64) :: place
        integer :: k, l, seen, i
        logical :: ok, all_ok
        allocate (w)
        call list_clear(w)
        do k = 0, size(impact) - 1
            impact(k) = 0
            if (random_below(3) == 0) cycle
            impact(k) = min(31, 1 + random_below(12) * merge(3, 1, random_below(30) == 0))
        end do
        call list_expect(w, [(real(count(impact == k), real64), k=0, CLASSES - 1)])
        do k = 0, size(impact) - 1
            if (impact(k) > 0) call list_add(w, int(k, int32), impact(k))
        end do
        call list_finish(w, 1000_int64)
        call blocks_read(w%table%b(:w%table%n), 0_int64, w%table%n, size(impact, kind=int64), blocks, ok)
        call test_assert(suite, ok .and. blocks%pages == count(impact > 0) .and. blocks%begin(3) > blocks%begin(2), 'layers')
        all_ok = ok
        seen = 0
        do l = 1, LAYERS
            do k = blocks%begin(l), blocks%begin(l + 1) - 1
                place = blocks%place(k) - 1000
                call read_pages(w%blocks%b(:w%blocks%n), place, blocks%first(k) - 1, int(blocks%count(k)), part, ok)
                all_ok = all_ok .and. ok .and. blocks%best(k) == maxval(part%impact(:part%n)) .and. &
                    place == blocks%place(k) - 1000 + blocks%length(k) .and. part%page(part%n) == blocks%last(k)
                do i = 1, part%n
                    all_ok = all_ok .and. impact(part%page(i)) == part%impact(i) .and. part%impact(i) >= blocks%least(l)
                    impact(part%page(i)) = 0
                end do
                seen = seen + part%n
            end do
        end do
        call test_assert(suite, all_ok .and. seen == blocks%pages .and. all(impact == 0), 'long list')
    end subroutine check_long_list

    subroutine check_damage()
        !! With bounds checked by the compiler this fails if a read leaves the bytes.
        type(bytes_t) :: a
        type(column_t) :: c
        type(dictionary_t) :: d
        type(entry_t) :: entry
        type(blocks_t) :: blocks
        type(short_t), allocatable :: short
        integer(int32) :: values(PACK_MAX)
        integer(int32), allocatable :: page(:), impact(:)
        integer(int64) :: place, group(PACK_MAX), number, found, next
        integer :: round, k
        logical :: ok
        allocate (short)
        do round = 1, 30000
            a%n = 0
            do k = 1, 1 + random_below(12)
                call add_long(a, int(random_below(merge(40, huge(0), k < 5)), int64))
            end do
            place = random_below(int(a%n) + 1)
            call unpack_numbers(a%b(:a%n), place, values, random_below(PACK_MAX + 1), ok)
            call short_read(a%b(:a%n), 1000_int64, short, ok)
            call short_find(a%b(:a%n), 1000_int64, 'abcdef', page, impact, ok)
            call blocks_read(a%b(:a%n), 0_int64, a%n, 1000000_int64, blocks, ok)
            call column_open(a%b(:a%n), 0_int64, a%n, c, ok)
            if (ok) call column_group(a%b(:a%n), c, int(random_below(9), int64), group, ok)
            call column_open(a%b(:a%n), 0_int64, a%n, c, ok)
            if (ok) call column_last_not_above(a%b(:a%n), c, 5_int64, number, found, next)
            call dictionary_open(a%b(:a%n), 0_int64, a%n, d, ok)
            if (ok) call dictionary_find(a%b(:a%n), d, 'abc', entry, next)
        end do
        call test_assert(suite, .true., 'random bytes')
    end subroutine check_damage

end program test_packing
