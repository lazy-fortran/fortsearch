module fortsearch_build
    !! An index file from a batch of pages, which stay in memory until the
    !! file is written.
    !!
    !!     call builder_open(builder, sink)
    !!     call builder_add(builder, page)
    !!     call builder_finish(builder, status)
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortstd_status, only: status_t
    use fortsearch_bytes, only: bytes_t
    use fortsearch_chains
    use fortsearch_hash, only: texts_t, texts_clear, texts_memory, number_of, text_of
    use fortsearch_keys, only: KEY_BYTES, key_of, key_number
    use fortsearch_language, only: guess_language
    use fortsearch_layout, only: address_host, site_key, add_record
    use fortsearch_lists, only: list_writer_t, list_clear, list_expect, list_add, class_of, CLASSES
    use fortsearch_pairs, only: pairs_t, linked_t, pairs_clear, pairs_end, pairs_word, pairs_filter, filter_bytes
    use fortsearch_postings, only: add_posting, read_posting
    use fortsearch_scoring, only: field_gains, impact_level, FIELDS, TITLE, HEADING, BODY, ADDRESS
    use fortsearch_short, only: LONG_LIST
    use fortsearch_sorting, only: sort_texts
    use fortsearch_storage, only: byte_sink_t
    use fortsearch_terms, only: terms_t, terms_of_word, language_number, OTHER_LANGUAGE, WHOLE
    use fortsearch_words, only: words_t, word_t, next_word
    use fortsearch_writer
    implicit none
    private
    public :: builder_open, builder_add, builder_finish, builder_bytes

    type, public :: page_t
        character(len=:), allocatable :: address         ! https://...
        character(len=:), allocatable :: title
        character(len=:), allocatable :: headings
        character(len=:), allocatable :: text
        character(len=:), allocatable :: identity        ! hash of the page, as the caller names it
        character(len=2) :: language = ''                ! by ISO 639. Guessed if empty
        integer(int64) :: time = 0                       ! seconds since 1970
    end type page_t

    type :: meaning_t
        !! The terms of a word are noted(first:last). It takes `places` in the text.
        integer(int32) :: first = 1, last = 0, places = 0
    end type meaning_t

    type, public :: builder_t
        private
        type(index_writer_t) :: file
        type(texts_t) :: terms                           ! by their keys, numbered as they come first
        type(texts_t) :: words                           ! seen before, with their terms in `meaning`
        type(meaning_t), allocatable :: meaning(:)
        integer(int32), allocatable :: noted(:)
        type(linked_t), allocatable :: linked(:)         ! for each of `noted`
        integer(int32) :: used = 0                       ! of `noted`
        type(chains_t) :: chains
        integer(int32), allocatable :: count(:), last(:)     ! by term: pages and the last of them
        integer(int32), allocatable :: slot(:)               ! by term, in the present page
        integer :: slots = 0
        integer(int32), allocatable :: slot_term(:), frequency(:, :)
        type(pairs_t) :: pairs                               ! of the present page
        type(bytes_t) :: filters                             ! of all pages
        type(bytes_t) :: scratch
        logical :: keeps_texts = .true.
    end type builder_t

contains

    subroutine builder_open(b, sink, keep_texts)
        !! A file without texts has no titles and passages for the hits. The
        !! caller has them in a store of his own and gives them to `hit_show`.
        type(builder_t), intent(out) :: b
        class(byte_sink_t), intent(in), target :: sink
        logical, intent(in), optional :: keep_texts
        if (present(keep_texts)) b%keeps_texts = keep_texts
        call writer_open(b%file, sink)
        call texts_clear(b%terms)
        call texts_clear(b%words)
        call chains_clear(b%chains)
        allocate (b%meaning(1024), b%noted(4096), b%linked(4096))
        allocate (b%count(1024), b%last(1024), b%slot(1024), source=0_int32)
        allocate (b%slot_term(1024), b%frequency(FIELDS, 1024))
    end subroutine builder_open

    pure integer(int64) function builder_bytes(b) result(n)
        !! What the lists, filters and tables of words take in memory so far. With
        !! many rare words the tables take more than the rest.
        type(builder_t), intent(in) :: b
        n = chains_memory(b%chains) + b%filters%n + texts_memory(b%terms) + texts_memory(b%words) + &
            12 * int(b%words%count, int64) + 20 * int(b%used, int64) + 12 * size(b%count, kind=int64)
    end function builder_bytes

    subroutine builder_add(b, page)
        type(builder_t), intent(inout) :: b
        type(page_t), intent(in) :: page
        character(len=255) :: key
        integer(int32) :: site
        integer :: lengths(FIELDS), language, first, last, n
        language = language_number(page%language)
        if (language == OTHER_LANGUAGE .and. page%language == '') language = guess_language(page%text)
        b%slots = 0
        call pairs_clear(b%pairs)
        call add_field(b, page%title, TITLE, language, lengths(TITLE))
        call add_field(b, page%headings, HEADING, language, lengths(HEADING))
        call add_field(b, page%text, BODY, language, lengths(BODY))
        call add_field(b, page%address, ADDRESS, language, lengths(ADDRESS))
        call close_page(b, int(b%file%pages, int32), lengths)
        call pairs_filter(b%pairs, b%filters)
        call address_host(page%address, first, last)
        call site_key(page%address(first:last), key, n)
        call writer_site(b%file, key(:n), site)
        call writer_page(b%file, max(page%time, 0_int64) / 60, language, site)
        b%scratch%n = 0
        if (b%keeps_texts) then
            call add_record(b%scratch, page%address, page%title, page%headings, page%identity, page%time, language, page%text)
        else
            call add_record(b%scratch, page%address, '', '', page%identity, page%time, language, '')
        end if
        call writer_text(b%file, b%scratch%b(:b%scratch%n))
    end subroutine builder_add

    subroutine add_field(b, text, field, language, length)
        !! Notes the terms of the text and which ones are neighbours.
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: text
        integer, intent(in) :: field, language
        integer, intent(out) :: length
        type(words_t) :: words
        type(word_t) :: word
        type(meaning_t) :: meaning
        integer :: k
        length = 0
        call pairs_end(b%pairs)
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            call find_meaning(b, word%text(:word%n), language, meaning)
            do k = meaning%first, meaning%last
                call note(b, b%noted(k), field)
            end do
            call pairs_word(b%pairs, b%linked(meaning%first:meaning%last), int(meaning%places))
            length = length + meaning%places
        end do
    end subroutine add_field

    subroutine find_meaning(b, word, language, meaning)
        !! The same for all occurrences of the word in this language.
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: word
        integer, intent(in) :: language
        type(meaning_t), intent(out) :: meaning
        type(terms_t) :: terms
        type(meaning_t), allocatable :: grown(:)
        integer(int32) :: number
        logical :: is_new
        call number_of(b%words, word//achar(2 + merge(1, 0, language == language_number('en')) + &
            merge(2, 0, language == language_number('de'))), number, is_new)
        if (is_new) then
            call terms_of_word(word, language, terms)
            if (number > size(b%meaning)) then
                allocate (grown(2 * size(b%meaning)))
                grown(:size(b%meaning)) = b%meaning
                call move_alloc(grown, b%meaning)
            end if
            call add_meaning(b, terms, b%meaning(number))
        end if
        meaning = b%meaning(number)
    end subroutine find_meaning

    subroutine add_meaning(b, terms, meaning)
        type(builder_t), intent(inout) :: b
        type(terms_t), intent(in) :: terms
        type(meaning_t), intent(out) :: meaning
        integer(int32) :: term
        integer :: k
        logical :: is_new
        meaning%first = b%used + 1
        if (terms%count > 0) meaning%places = terms%places
        do k = 1, terms%count
            call number_of(b%terms, key_of(terms%text(k) (:terms%n(k))), term, is_new)
            if (is_new) call new_term(b, term)
            if (b%used == size(b%noted)) call more_noted(b)
            b%used = b%used + 1
            b%noted(b%used) = term
            b%linked(b%used) = linked_t(key_number(key_of(terms%text(k) (:terms%n(k)))), &
                int(merge(-1, terms%place(k), terms%kind(k) == WHOLE), int8))
        end do
        meaning%last = b%used
    end subroutine add_meaning

    subroutine more_noted(b)
        type(builder_t), intent(inout) :: b
        type(linked_t), allocatable :: grown(:)
        call double(b%noted)
        allocate (grown(size(b%noted)))
        grown(:size(b%linked)) = b%linked
        call move_alloc(grown, b%linked)
    end subroutine more_noted

    subroutine double(a)
        integer(int32), allocatable, intent(inout) :: a(:)
        integer(int32), allocatable :: grown(:)
        allocate (grown(2 * size(a)))
        grown(:size(a)) = a
        grown(size(a) + 1:) = 0
        call move_alloc(grown, a)
    end subroutine double

    subroutine new_term(b, term)
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: term
        if (term > size(b%count)) then
            call double(b%count)
            call double(b%last)
            call double(b%slot)
        end if
        b%count(term) = 0
        b%last(term) = -1
        b%slot(term) = 0
        call chain_new(b%chains, term)
    end subroutine new_term

    subroutine note(b, term, field)
        !! One more in the present page.
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: term
        integer, intent(in) :: field
        integer(int32), allocatable :: grown(:, :)
        integer :: s
        s = b%slot(term)
        if (s == 0) then
            if (b%slots == size(b%slot_term)) then
                call double(b%slot_term)
                allocate (grown(FIELDS, 2 * b%slots))
                grown(:, :b%slots) = b%frequency
                call move_alloc(grown, b%frequency)
            end if
            b%slots = b%slots + 1
            s = b%slots
            b%slot(term) = s
            b%slot_term(s) = term
            b%frequency(:, s) = 0
        end if
        b%frequency(field, s) = b%frequency(field, s) + 1
    end subroutine note

    subroutine close_page(b, page, lengths)
        !! Adds what was noted to the chains of the terms.
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: page
        integer, intent(in) :: lengths(FIELDS)
        real(real32) :: gain(FIELDS)
        integer(int32) :: term
        integer :: s
        gain = field_gains(lengths)
        do s = 1, b%slots
            term = b%slot_term(s)
            b%scratch%n = 0
            call add_posting(b%scratch, page, b%last(term), impact_level(b%frequency(:, s), gain))
            call chain_add(b%chains, term, b%scratch%b(:b%scratch%n))
            b%last(term) = page
            b%count(term) = b%count(term) + 1
            b%slot(term) = 0
        end do
    end subroutine close_page

    subroutine builder_finish(b, status)
        !! Writes the pairs, the terms and what stays local.
        type(builder_t), intent(inout) :: b
        type(status_t), intent(out) :: status
        integer(int32), allocatable :: order(:)
        type(list_writer_t), allocatable :: list
        integer :: k
        call writer_texts_done(b%file)
        call write_filters(b)
        allocate (list)
        call sort_texts(b%terms, order)
        do k = 1, size(order)
            call write_list(b, order(k), list)
        end do
        call writer_finish(b%file)
        status = b%file%status
    end subroutine builder_finish

    subroutine write_filters(b)
        type(builder_t), intent(inout) :: b
        integer(int64) :: place, n
        integer :: level
        place = 0
        do while (place < b%filters%n)
            level = b%filters%b(place + 1)
            n = filter_bytes(level)
            call writer_pairs(b%file, level, b%filters%b(place + 2:place + 1 + n))
            place = place + 1 + n
        end do
        call writer_pairs_done(b%file)
    end subroutine write_filters

    subroutine write_list(b, term, list)
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: term
        type(list_writer_t), intent(inout) :: list
        real(real64) :: class_count(0:CLASSES - 1)
        character(len=KEY_BYTES) :: key
        integer(int64) :: place, first, last
        integer(int32) :: page, before, impact
        integer :: k, pass
        logical :: ok
        b%scratch%n = 0
        call chain_read(b%chains, term, b%scratch)
        call list_clear(list)
        class_count = 0
        do pass = merge(1, 2, b%count(term) >= LONG_LIST), 2      ! the first one only counts
            place = 0
            before = -1
            do k = 1, b%count(term)
                call read_posting(b%scratch%b(:b%scratch%n), place, before, page, impact, ok)
                if (.not. ok) error stop 'fortsearch: chain of a term is damaged'
                before = page
                if (pass == 1) then
                    class_count(class_of(impact)) = class_count(class_of(impact)) + 1
                else
                    call list_add(list, page, impact)
                end if
            end do
            if (pass == 1) call list_expect(list, class_count)
        end do
        call text_of(b%terms, term, first, last)
        key = b%terms%bytes(first:last)
        call writer_term(b%file, key, list)
    end subroutine write_list

end module fortsearch_build
