module fortsearch_sources
    !! What an index file says about a question before its blocks are read:
    !! where each term may occur, and the largest score of the pages with a
    !! block. A cell are some pages that follow each other.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_columns, only: column_range
    use fortsearch_dictionary, only: dictionary_find, entry_t
    use fortsearch_index, only: index_t, index_list, index_short_block
    use fortsearch_keys, only: KEY_BYTES, key_of
    use fortsearch_layout, only: site_key
    use fortsearch_lists, only: blocks_t
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_postings, only: postings_t, read_pages, BLOCK_MAX
    use fortsearch_question
    use fortsearch_short, only: short_find
    implicit none
    private
    public :: index_has_site
    public :: source_open, source_filter, source_bounds, source_short, source_unpack, source_know, first_block, meets_groups

    integer, parameter, public :: NO_TERM = 0, IN_BLOCKS = 1, MAYBE_SHORT = 2             ! kinds
    integer, parameter, public :: NO_PAGE = 0, SOME_PAGES = 1, ALL_PAGES = 2               ! of a cell pass the filter
    integer, parameter :: CELLS_WANTED = 65536
    integer(int32), parameter :: NEVER = -huge(0_int32) / 2

    type, public :: source_term_t
        integer :: kind = NO_TERM
        character(len=KEY_BYTES) :: key = ''
        logical :: is_excluded = .false.
        type(blocks_t) :: blocks
        integer(int8), allocatable :: round(:)           ! in which each block was read, 0 if it was not
        integer(int64), allocatable :: at(:)             ! where it is in the bytes of this round
        integer(int32), allocatable :: possible(:)       ! largest score of a page with a posting in the block
        integer(int64) :: short_place = 0, short_length = 0, short_at = 0
        ! The pages of the first `known` blocks, each from (k - 1) * 128 + 1 on: all of a short list, upper layers of a long one.
        integer :: known = 0, to_know = 0
        integer(int32), allocatable :: page(:), impact(:)
    end type source_term_t

    type, public :: source_t
        integer :: cells = 0, shift = 7                  ! a cell has 2**shift pages
        type(source_term_t), allocatable :: term(:)      ! of the question
        integer(int8), allocatable :: passes(:)          ! by the filter, for each group of 128 pages from 0
        logical :: has_filter = .false.
        integer(int32), allocatable :: total(:)          ! largest score of a cell, or less than 1 if it has no result
        integer(int32), allocatable :: best(:, :)        ! by cell and term, or -1
        integer(int64) :: site_first(SITES_MAX) = 0, site_last(SITES_MAX) = -1
    end type source_t

contains

    subroutine source_open(s, index, q, ok)
        type(source_t), intent(inout) :: s
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        logical, intent(out) :: ok
        logical :: found
        integer :: t, n
        ok = .true.
        s%shift = 7
        do while (shiftr(index%pages, s%shift) >= CELLS_WANTED)
            s%shift = s%shift + 1
        end do
        s%cells = int(shiftr(index%pages - 1, s%shift)) + 1
        allocate (s%term(q%terms))
        do t = 1, q%terms
            if (.not. q%term(t)%is_sought) cycle
            associate (term => s%term(t))
                term%key = key_of(q%term(t)%text(:q%term(t)%n))
                term%is_excluded = q%group(group_of(q, q%term(t)%unit))%role == EXCLUDED_GROUP
                call index_list(index, term%key, term%blocks, found, ok)
                if (.not. ok) return
                if (found) then
                    term%kind = IN_BLOCKS
                    n = term%blocks%n
                    allocate (term%round(n), source=0_int8)
                    allocate (term%at(n), term%possible(n))
                else
                    call index_short_block(index, term%key, term%short_place, term%short_length)
                    if (term%short_length > 0) term%kind = MAYBE_SHORT
                end if
            end associate
        end do
    end subroutine source_open

    ! --- filter -----------------------------------------------------------------

    subroutine source_filter(s, index, q, ok)
        !! Site, language and time by the smallest and largest value of 128 pages.
        type(source_t), intent(inout) :: s
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        logical, intent(out) :: ok
        integer(int64) :: g, groups, low, high, place, k
        integer :: state
        ok = .true.
        s%has_filter = q%language /= 0 .or. q%after > 0 .or. q%before < huge(0_int64) .or. q%sites > 0 .or. &
            allocated(index%removed)
        if (.not. s%has_filter) return
        groups = (index%pages + PACK_MAX - 1) / PACK_MAX
        allocate (s%passes(0:max(groups, 1_int64) - 1), source=int(ALL_PAGES, int8))
        do k = 1, q%sites
            call site_range(index, q%site(k) (:q%site_n(k)), s%site_first(k), s%site_last(k))
        end do
        do g = 0, groups - 1
            state = ALL_PAGES
            if (q%language /= 0) then
                call column_range(index%top, index%language, g, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, inside(low, high, int(q%language, int64), int(q%language, int64)))
            end if
            if (state > NO_PAGE .and. (q%after > 0 .or. q%before < huge(0_int64))) then
                call column_range(index%top, index%time, g, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, inside(low, high, first_minute(q%after), first_minute(q%before) - 1))
            end if
            if (state > NO_PAGE .and. q%sites > 0) then
                call column_range(index%top, index%site, g, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, best_site(s, q%sites, low, high))
            end if
            if (allocated(index%removed)) then
                if (state == ALL_PAGES .and. any(index%removed(2 * g:min(2 * g + 1, index%pages / 64)) /= 0)) state = SOME_PAGES
            end if
            s%passes(g) = int(state, int8)
        end do
    end subroutine source_filter

    pure integer(int64) function first_minute(seconds)
        !! The first whole minute not before this time.
        integer(int64), intent(in) :: seconds
        first_minute = seconds / 60
        if (first_minute * 60 < seconds) first_minute = first_minute + 1
    end function first_minute

    pure integer function inside(low, high, first, last)
        integer(int64), intent(in) :: low, high, first, last
        inside = SOME_PAGES
        if (low >= first .and. high <= last) inside = ALL_PAGES
        if (high < first .or. low > last) inside = NO_PAGE
    end function inside

    pure integer function best_site(s, sites, low, high) result(state)
        type(source_t), intent(in) :: s
        integer, intent(in) :: sites
        integer(int64), intent(in) :: low, high
        integer :: k
        state = NO_PAGE
        do k = 1, sites
            if (s%site_last(k) < s%site_first(k)) cycle
            state = max(state, inside(low, high, s%site_first(k), s%site_last(k)))
        end do
    end function best_site

    logical function index_has_site(index, host)
        !! Whether a page is from this domain or one in it, removed or not. Needs no storage.
        type(index_t), intent(in) :: index
        character(len=*), intent(in) :: host
        character(len=255) :: key
        integer(int64) :: first, last
        integer :: n
        call site_key(host, key, n)
        call site_range(index, key(:n), first, last)
        index_has_site = first <= last
    end function index_has_site

    subroutine site_range(index, key, first, last)
        !! The numbers of the site and of those in it, which begin with its key and the character 1.
        type(index_t), intent(in) :: index
        character(len=*), intent(in) :: key
        integer(int64), intent(out) :: first, last
        type(entry_t) :: entry
        integer(int64) :: next
        call dictionary_find(index%top, index%sites, key, entry, next)
        first = next
        if (entry%number > 0) then
            if (entry%n == len(key) .and. entry%key(:entry%n) == key) first = entry%value
        end if
        call dictionary_find(index%top, index%sites, key//achar(1)//repeat(char(255), 8), entry, next)
        last = next - 1
    end subroutine site_range

    ! --- largest scores -----------------------------------------------------------

    subroutine source_bounds(s, q, score)
        type(source_t), intent(inout) :: s
        type(question_t), intent(in) :: q
        integer(int32), intent(in) :: score(0:, :)
        call find_totals(s, q, score)
        call find_possible(s, q, score)
    end subroutine source_bounds

    subroutine find_totals(s, q, score)
        !! `best`, and `total` if the cell may have all that is required. Terms
        !! of which nothing is known yet are taken for present and count 0.
        type(source_t), intent(inout) :: s
        type(question_t), intent(in) :: q
        integer(int32), intent(in) :: score(0:, :)               ! by level of the impact and term
        integer(int64) :: units, everywhere
        integer(int32) :: bound
        integer :: t, k, l, c, i
        if (.not. allocated(s%best)) allocate (s%best(0:max(s%cells, 1) - 1, q%terms))
        s%best = -1
        everywhere = 0
        do t = 1, q%terms
            if (s%term(t)%kind == MAYBE_SHORT) everywhere = ibset(everywhere, q%term(t)%unit)
            if (s%term(t)%kind /= IN_BLOCKS) cycle
            associate (term => s%term(t), blocks => s%term(t)%blocks)
                do k = 1, term%known
                    do i = (k - 1) * BLOCK_MAX + 1, (k - 1) * BLOCK_MAX + blocks%count(k)
                        c = shiftr(term%page(i), s%shift)
                        s%best(c, t) = max(s%best(c, t), score(term%impact(i), t))
                    end do
                end do
                do k = term%known + 1, blocks%n
                    bound = score(blocks%best(k), t)
                    c = shiftr(blocks%first(k), s%shift)
                    l = shiftr(blocks%last(k), s%shift)
                    s%best(c:l, t) = max(s%best(c:l, t), bound)
                end do
            end associate
        end do
        if (allocated(s%total)) deallocate (s%total)
        allocate (s%total(0:max(s%cells, 1) - 1), source=0_int32)
        do t = 1, q%terms
            s%total = s%total + max(s%best(:, t), 0)
        end do
        if (any(q%group(:q%groups)%role == REQUIRED_GROUP)) then
            do c = 0, s%cells - 1
                units = everywhere
                do t = 1, q%terms
                    if (s%best(c, t) >= 0) units = ibset(units, q%term(t)%unit)
                end do
                if (.not. meets_groups(q, units, .true.)) s%total(c) = NEVER
            end do
        end if
        if (s%has_filter) call drop_filtered(s)
    end subroutine find_totals

    subroutine drop_filtered(s)
        type(source_t), intent(inout) :: s
        integer :: c, first, last
        do c = 0, s%cells - 1
            first = shiftl(c, s%shift - 7)
            last = min(shiftl(c + 1, s%shift - 7), size(s%passes)) - 1
            if (all(s%passes(first:last) == NO_PAGE)) s%total(c) = NEVER
        end do
    end subroutine drop_filtered

    subroutine find_possible(s, q, score)
        !! For each block the largest score of a page in it, by its own bound
        !! and those of the other terms in its cells.
        type(source_t), intent(inout) :: s
        type(question_t), intent(in) :: q
        integer(int32), intent(in) :: score(0:, :)
        integer(int32), allocatable :: others(:)
        integer(int32) :: most
        integer :: t, k
        allocate (others(0:size(s%total) - 1))
        do t = 1, q%terms
            if (s%term(t)%kind /= IN_BLOCKS) cycle
            others = s%total - max(s%best(:, t), 0)
            associate (term => s%term(t), blocks => s%term(t)%blocks)
                do k = 1, blocks%n
                    most = maxval(others(shiftr(blocks%first(k), s%shift):shiftr(blocks%last(k), s%shift)))
                    term%possible(k) = max(most + score(blocks%best(k), t), 0)
                end do
            end associate
        end do
    end subroutine find_possible

    pure integer function group_of(q, unit) result(group)
        type(question_t), intent(in) :: q
        integer, intent(in) :: unit
        do group = 1, q%groups - 1
            if (q%group(group)%whole == unit) return
            if (unit >= q%group(group)%first_part .and. unit <= q%group(group)%last_part) return
        end do
        group = max(group, 1)
    end function group_of

    pure logical function meets_groups(q, units, ignore_excluded)
        !! Whether a page with these units has all that is required and nothing excluded.
        type(question_t), intent(in) :: q
        integer(int64), intent(in) :: units
        logical, intent(in) :: ignore_excluded
        integer(int64) :: parts
        integer :: g
        logical :: has
        meets_groups = .true.
        do g = 1, q%groups
            associate (group => q%group(g))
                if (group%role /= REQUIRED_GROUP .and. group%role /= EXCLUDED_GROUP) cycle
                if (group%role == EXCLUDED_GROUP .and. ignore_excluded) cycle
                has = btest(units, group%whole)
                if (.not. has .and. group%last_part >= group%first_part) then
                    parts = shiftl(maskr(group%last_part - group%first_part + 1, int64), group%first_part)
                    has = iand(units, parts) == parts
                end if
                if (has .eqv. group%role == EXCLUDED_GROUP) then
                    meets_groups = .false.
                    return
                end if
            end associate
        end do
    end function meets_groups

    ! --- blocks -----------------------------------------------------------------------

    pure integer function first_block(term, layer, page) result(k)
        !! The first one of the layer that ends at this page or behind it.
        type(source_term_t), intent(in) :: term
        integer, intent(in) :: layer
        integer(int32), intent(in) :: page
        integer :: high, middle
        k = term%blocks%begin(layer)
        high = term%blocks%begin(layer + 1)
        do while (k < high)
            middle = (k + high) / 2
            if (term%blocks%last(middle) < page) then
                k = middle + 1
            else
                high = middle
            end if
        end do
    end function first_block

    subroutine source_unpack(term, k, bytes, postings, ok)
        !! Block k of a term. `bytes` are those of its round.
        type(source_term_t), intent(in) :: term
        integer, intent(in) :: k
        integer(int8), intent(in), contiguous :: bytes(:)
        type(postings_t), intent(inout) :: postings
        logical, intent(out) :: ok
        integer(int64) :: place
        place = term%at(k)
        call read_pages(bytes, place, term%blocks%first(k) - 1, int(term%blocks%count(k)), postings, ok)
        if (ok) ok = postings%page(postings%n) == term%blocks%last(k)
        if (.not. ok) postings%n = 0
    end subroutine source_unpack

    subroutine source_know(term, blocks, bytes, ok)
        !! Unpacks the first blocks for good.
        type(source_term_t), intent(inout) :: term
        integer, intent(in) :: blocks
        integer(int8), intent(in), contiguous :: bytes(:)
        logical, intent(out) :: ok
        type(postings_t) :: postings
        integer :: k, begin
        ok = .true.
        allocate (term%page(blocks * BLOCK_MAX), term%impact(blocks * BLOCK_MAX))
        do k = 1, blocks
            call source_unpack(term, k, bytes, postings, ok)
            if (.not. ok) return
            begin = (k - 1) * BLOCK_MAX
            term%page(begin + 1:begin + postings%n) = postings%page(:postings%n)
            term%impact(begin + 1:begin + postings%n) = postings%impact(:postings%n)
        end do
        term%known = blocks
    end subroutine source_know

    ! --- short lists ----------------------------------------------------------------

    subroutine source_short(term, index, bytes, ok)
        !! Looks for the term in the block that would have it. Its pages get
        !! blocks in memory as those of a long list have them in the file.
        type(source_term_t), intent(inout) :: term
        type(index_t), intent(in) :: index
        integer(int8), intent(in), contiguous :: bytes(:)
        logical, intent(out) :: ok
        integer :: k, n, pages
        call short_find(bytes, index%pages, term%key, term%page, term%impact, ok)
        term%kind = NO_TERM
        if (.not. ok) return
        pages = size(term%page)
        if (pages == 0) return
        term%kind = IN_BLOCKS
        associate (blocks => term%blocks)
            blocks%pages = pages
            blocks%n = (pages + BLOCK_MAX - 1) / BLOCK_MAX
            term%known = blocks%n
            blocks%begin(1) = 1
            blocks%begin(2:) = blocks%n + 1
            allocate (blocks%first(blocks%n), blocks%last(blocks%n), blocks%best(blocks%n), blocks%count(blocks%n))
            allocate (term%possible(blocks%n))
            allocate (term%round(blocks%n), source=1_int8)
            do k = 1, blocks%n
                n = min(pages, k * BLOCK_MAX)
                blocks%first(k) = term%page((k - 1) * BLOCK_MAX + 1)
                blocks%last(k) = term%page(n)
                blocks%count(k) = n - (k - 1) * BLOCK_MAX
                blocks%best(k) = maxval(term%impact((k - 1) * BLOCK_MAX + 1:n))
            end do
        end associate
    end subroutine source_short

end module fortsearch_sources
