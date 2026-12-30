module fortsearch_build
    !! An index file from a batch of pages, which stay in memory until the
    !! file is written.
    !!
    !!     call builder_open(builder, sink)
    !!     call builder_add(builder, page)
    !!     call builder_finish(builder, status)
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t
    use fortsearch_bytes, only: bytes_t
    use fortsearch_chains
    use fortsearch_hash, only: texts_t, texts_clear, number_of, text_of
    use fortsearch_language, only: guess_language
    use fortsearch_layout, only: address_host, site_key, add_record
    use fortsearch_lists, only: list_writer_t, list_clear, list_add_block
    use fortsearch_postings, only: block_t, block_reserve, add_posting, read_posting, POSITIONS_MAX
    use fortsearch_scoring, only: scorer_t, make_scorer, frequency_level, length_level, FIELDS, TITLE, HEADING, BODY, &
        ADDRESS, BLOCK_MAX
    use fortsearch_sorting, only: sort_texts
    use fortsearch_storage, only: byte_sink_t
    use fortsearch_terms, only: terms_t, terms_of_word, language_number, OTHER_LANGUAGE
    use fortsearch_words, only: words_t, word_t, next_word
    use fortsearch_writer
    implicit none
    private
    public :: builder_open, builder_add, builder_finish, builder_bytes

    integer, parameter, public :: FIELD_GAP = 64         ! positions between two fields, so that no phrase crosses them

    type, public :: page_t
        character(len=:), allocatable :: address         ! https://...
        character(len=:), allocatable :: title
        character(len=:), allocatable :: headings
        character(len=:), allocatable :: text
        character(len=:), allocatable :: identity        ! hash of the page, as the caller names it
        character(len=2) :: language = ''                ! by ISO 639. Guessed if empty
        integer(int64) :: time = 0                       ! seconds since 1970
    end type page_t

    type, public :: builder_t
        private
        type(index_writer_t) :: file
        type(scorer_t) :: scorer
        type(texts_t) :: terms, words                    ! `words`: seen before, with their terms in `meaning`
        integer(int32), allocatable :: meaning(:), meaning_begin(:)
        integer(int32) :: meanings = 0
        type(chains_t) :: chains
        integer(int32), allocatable :: count(:), last(:)     ! pages of a term and the last of them
        integer(int32), allocatable :: slot(:)               ! of a term in the present page
        ! the present page
        integer :: slots = 0, occurrences = 0
        integer(int32), allocatable :: slot_term(:), frequency(:, :), slot_begin(:)
        integer(int32), allocatable :: at_slot(:), at_position(:), sorted(:)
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
        call make_scorer(b%scorer)
        call texts_clear(b%terms)
        call texts_clear(b%words)
        call chains_clear(b%chains)
        allocate (b%meaning(4096), b%meaning_begin(1024), b%count(1024), b%last(1024), b%slot(1024))
        allocate (b%slot_term(1024), b%frequency(FIELDS, 1024), b%slot_begin(1025))
        allocate (b%at_slot(4096), b%at_position(4096), b%sorted(4096))
        b%slot = 0
        b%meaning_begin(1) = 1
    end subroutine builder_open

    pure integer(int64) function builder_bytes(b) result(n)
        !! What the lists take in memory so far.
        type(builder_t), intent(in) :: b
        n = b%chains%used
    end function builder_bytes

    subroutine builder_add(b, page)
        type(builder_t), intent(inout) :: b
        type(page_t), intent(in) :: page
        character(len=255) :: key
        integer(int32) :: site
        integer :: lengths(FIELDS), language, first, last, n
        integer(int64) :: position
        language = language_number(page%language)
        if (language == OTHER_LANGUAGE .and. page%language == '') language = guess_language(page%text)
        b%slots = 0
        b%occurrences = 0
        position = 0
        call add_field(b, page%title, TITLE, language, position, lengths(TITLE))
        call add_field(b, page%headings, HEADING, language, position, lengths(HEADING))
        call add_field(b, page%text, BODY, language, position, lengths(BODY))
        call add_field(b, page%address, ADDRESS, OTHER_LANGUAGE, position, lengths(ADDRESS))
        call close_page(b, int(b%file%pages, int32))
        call address_host(page%address, first, last)
        call site_key(page%address(first:last), key, n)
        call writer_site(b%file, key(:n), site)
        do n = 1, FIELDS
            lengths(n) = length_level(b%scorer, lengths(n))
        end do
        call writer_page(b%file, lengths, max(page%time, 0_int64) / 60, language, site)
        b%scratch%n = 0
        if (b%keeps_texts) then
            call add_record(b%scratch, page%address, page%title, page%identity, page%time, language, page%text)
        else
            call add_record(b%scratch, page%address, '', page%identity, page%time, language, '')
        end if
        call writer_text(b%file, b%scratch%b(:b%scratch%n))
    end subroutine builder_add

    subroutine add_field(b, text, field, language, position, length)
        !! Notes the terms of the text. `position` counts words over all fields.
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: text
        integer, intent(in) :: field, language
        integer(int64), intent(inout) :: position
        integer, intent(out) :: length
        type(words_t) :: words
        type(word_t) :: word
        integer :: k, first, last, places
        length = 0
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            call find_meaning(b, word%text(:word%n), language, first, last, places)
            do k = first, last, 2
                call note(b, b%meaning(k), field, int(min(position + b%meaning(k + 1), int(huge(0_int32), int64)), int32))
            end do
            position = position + places
            length = length + places
        end do
        position = position + FIELD_GAP
    end subroutine add_field

    subroutine find_meaning(b, word, language, first, last, places)
        !! Pairs of term and place in b%meaning(first:last), the same for all
        !! occurrences of the word.
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: word
        integer, intent(in) :: language
        integer, intent(out) :: first, last, places
        type(terms_t) :: terms
        integer(int32), allocatable :: grown(:)
        integer(int32) :: number, term
        integer :: k
        logical :: is_new
        call number_of(b%words, word//achar(2 + merge(1, 0, language == language_number('en')) + &
            merge(2, 0, language == language_number('de'))), number, is_new)
        if (is_new) then
            call terms_of_word(word, language, terms)
            if (number + 1 > size(b%meaning_begin)) call double(b%meaning_begin)
            if (b%meanings + 2 * terms%count + 1 > size(b%meaning)) then
                allocate (grown(2 * size(b%meaning) + 2 * terms%count))
                grown(:b%meanings) = b%meaning(:b%meanings)
                call move_alloc(grown, b%meaning)
            end if
            b%meaning(b%meanings + 1) = terms%places
            do k = 1, terms%count
                call number_of(b%terms, terms%text(k) (:terms%n(k)), term, is_new)
                if (is_new) call new_term(b, term)
                b%meaning(b%meanings + 2 * k) = term
                b%meaning(b%meanings + 2 * k + 1) = terms%place(k)
            end do
            b%meanings = b%meanings + 2 * terms%count + 1
            b%meaning_begin(number + 1) = b%meanings + 1
        end if
        first = b%meaning_begin(number) + 1
        last = b%meaning_begin(number + 1) - 1
        places = b%meaning(first - 1)
    end subroutine find_meaning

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

    subroutine note(b, term, field, position)
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: term, position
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
                deallocate (b%slot_begin)
                allocate (b%slot_begin(2 * b%slots + 1))
            end if
            b%slots = b%slots + 1
            s = b%slots
            b%slot(term) = s
            b%slot_term(s) = term
            b%frequency(:, s) = 0
        end if
        if (b%occurrences == size(b%at_slot)) then
            call double(b%at_slot)
            call double(b%at_position)
            call double(b%sorted)
        end if
        b%occurrences = b%occurrences + 1
        b%at_slot(b%occurrences) = s
        b%at_position(b%occurrences) = position
        b%frequency(field, s) = b%frequency(field, s) + 1
    end subroutine note

    subroutine close_page(b, page)
        !! Adds what was noted to the chains of the terms.
        type(builder_t), intent(inout) :: b
        integer(int32), intent(in) :: page
        integer(int32) :: level(FIELDS), term, begin
        integer :: s, k, f
        begin = 1
        do s = 1, b%slots
            b%slot_begin(s) = begin
            begin = begin + sum(b%frequency(:, s))
        end do
        do k = 1, b%occurrences
            s = b%at_slot(k)
            b%sorted(b%slot_begin(s)) = b%at_position(k)
            b%slot_begin(s) = b%slot_begin(s) + 1
        end do
        do s = 1, b%slots
            term = b%slot_term(s)
            begin = b%slot_begin(s) - sum(b%frequency(:, s))
            do f = 1, FIELDS
                level(f) = frequency_level(b%frequency(f, s))
            end do
            b%scratch%n = 0
            call add_posting(b%scratch, page, b%last(term), level, &
                b%sorted(begin:min(b%slot_begin(s) - 1, begin + POSITIONS_MAX - 1)))
            call chain_add(b%chains, term, b%scratch%b(:b%scratch%n))
            b%last(term) = page
            b%count(term) = b%count(term) + 1
            b%slot(term) = 0
        end do
    end subroutine close_page

    subroutine builder_finish(b, status)
        !! Writes the terms and what stays local.
        type(builder_t), intent(inout) :: b
        type(status_t), intent(out) :: status
        integer(int8), allocatable :: lengths(:, :)
        integer(int32), allocatable :: order(:)
        type(list_writer_t) :: list
        type(block_t) :: block
        integer(int64) :: k, first, last
        integer :: f
        call writer_texts_done(b%file)
        allocate (lengths(0:max(b%file%pages, 1_int64) - 1, FIELDS))
        do f = 1, FIELDS
            if (b%file%pages > 0) lengths(:, f) = b%file%lengths(f)%b(:b%file%pages)
        end do
        call block_reserve(block)
        call sort_texts(b%terms, order)
        do k = 1, size(order)
            call text_of(b%terms, order(k), first, last)
            b%scratch%n = 0
            call chain_read(b%chains, order(k), b%scratch)
            if (b%count(order(k)) < BLOCK_MAX) then
                call writer_rare(b%file, b%terms%bytes(first:last), b%count(order(k)), b%scratch%b(:b%scratch%n))
            else
                call write_long(b, b%count(order(k)), lengths, block, list)
                call writer_list(b%file, b%terms%bytes(first:last), list)
            end if
        end do
        call writer_finish(b%file)
        status = b%file%status
    end subroutine builder_finish

    subroutine write_long(b, pages, lengths, block, list)
        !! The list of a term from its chain, which lies in b%scratch.
        type(builder_t), intent(in) :: b
        integer(int32), intent(in) :: pages
        integer(int8), intent(in), contiguous :: lengths(0:, :)
        type(block_t), intent(inout) :: block
        type(list_writer_t), intent(inout) :: list
        integer(int64) :: place
        integer(int32) :: k, before
        logical :: ok
        call list_clear(list)
        place = 0
        before = -1
        block%postings%n = 0
        do k = 1, pages
            call read_posting(b%scratch%b(:b%scratch%n), place, block, before, ok)
            if (.not. ok) error stop 'fortsearch: chain of a term is damaged'
            before = block%postings%page(block%postings%n)
            if (block%postings%n < BLOCK_MAX .and. k < pages) cycle
            call list_add_block(list, block, b%scorer, lengths)
            block%postings%n = 0
        end do
    end subroutine write_long

end module fortsearch_build
