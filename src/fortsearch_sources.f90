module fortsearch_sources
    !! What an index file says about a question without its blocks: where each
    !! term may occur, and the largest score of each cell. A cell are 128 pages
    !! that follow each other, no more than a block of a list spans.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortsearch_bytes, only: read_number
    use fortsearch_columns, only: column_range
    use fortsearch_dictionary, only: dictionary_find, dictionary_next, entry_t
    use fortsearch_index, only: index_t, index_list, index_rare_block
    use fortsearch_lists, only: blocks_t
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_postings, only: block_t, block_reserve, read_posting
    use fortsearch_question
    use fortsearch_scoring, only: scorer_t, block_impacts, FIELDS, BLOCK_MAX, IMPACT_LEVELS
    implicit none
    private
    public :: source_open, source_filter, source_totals, source_rare, source_possible, block_with, block_bound, meets_groups

    integer, parameter, public :: NO_TERM = 0, IN_BLOCKS = 1, MAYBE_RARE = 2, RARE = 3     ! kinds
    integer, parameter, public :: NO_PAGE = 0, SOME_PAGES = 1, ALL_PAGES = 2               ! of a cell pass the filter
    integer, parameter, public :: CELL = PACK_MAX

    type, public :: source_term_t
        integer :: kind = NO_TERM
        type(blocks_t) :: blocks
        logical, allocatable :: needed(:)                ! blocks
        integer(int64), allocatable :: at(:), positions_at(:)    ! where they are in the bytes that were read
        integer(int64) :: rare_place = 0, rare_length = 0, rare_at = 0
        type(block_t), allocatable :: rare               ! its few pages
        real(real32) :: rare_impact(BLOCK_MAX) = 0
    end type source_term_t

    type, public :: source_t
        integer :: cells = 0
        type(source_term_t) :: term(TERMS_IN_QUESTION)
        integer(int8), allocatable :: passes(:)          ! by the filter, for each cell from 0
        integer(int32), allocatable :: total(:)          ! largest score
        logical, allocatable :: live(:)                  ! cells that may have a result
        logical, allocatable :: planned(:)               ! by what was known before the first round
        integer(int64) :: site_first(SITES_MAX) = 0, site_last(SITES_MAX) = -1
    end type source_t

contains

    subroutine source_open(s, index, q, ok)
        type(source_t), intent(inout) :: s
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        logical, intent(out) :: ok
        logical :: found
        integer :: t
        ok = .true.
        s%cells = int((index%pages + CELL - 1) / CELL)
        do t = 1, q%terms
            associate (term => s%term(t), text => q%term(t)%text(:q%term(t)%n))
                term%kind = NO_TERM
                call index_list(index, text, term%blocks, found, ok)
                if (.not. ok) return
                if (found) then
                    term%kind = IN_BLOCKS
                    if (allocated(term%needed)) deallocate (term%needed, term%at, term%positions_at)
                    allocate (term%needed(term%blocks%n), source=.false.)
                    allocate (term%at(term%blocks%n), term%positions_at(term%blocks%n))
                else
                    call index_rare_block(index, text, term%rare_place, term%rare_length)
                    if (term%rare_length > 0) term%kind = MAYBE_RARE
                end if
            end associate
        end do
    end subroutine source_open

    ! --- filter -----------------------------------------------------------------

    subroutine source_filter(s, index, q, ok)
        !! Site, language and time by the smallest and largest value in a cell.
        type(source_t), intent(inout) :: s
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        logical, intent(out) :: ok
        integer(int64) :: c, low, high, place, k
        integer :: state
        ok = .true.
        if (allocated(s%passes)) deallocate (s%passes)
        allocate (s%passes(0:max(s%cells, 1) - 1), source=int(ALL_PAGES, int8))
        do k = 1, q%sites
            call site_range(index, q%site(k) (:q%site_n(k)), s%site_first(k), s%site_last(k))
        end do
        do c = 0, s%cells - 1
            state = ALL_PAGES
            if (q%language /= 0) then
                call column_range(index%top, index%language, c, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, inside(low, high, int(q%language, int64), int(q%language, int64)))
            end if
            if (state > NO_PAGE .and. (q%after > 0 .or. q%before < huge(0_int64))) then
                call column_range(index%top, index%time, c, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, inside(low, high, first_minute(q%after), first_minute(q%before) - 1))
            end if
            if (state > NO_PAGE .and. q%sites > 0) then
                call column_range(index%top, index%site, c, low, high, place)
                ok = ok .and. low >= 0
                state = min(state, best_site(s, q%sites, low, high))
            end if
            if (allocated(index%removed)) then
                if (state == ALL_PAGES .and. any(index%removed(2 * c:min(2 * c + 1, index%pages / 64)) /= 0)) state = SOME_PAGES
            end if
            s%passes(c) = int(state, int8)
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

    pure integer(int32) function block_bound(factor, best)
        !! No score is larger if the impact is at most best / 255.
        real(real32), intent(in) :: factor
        integer(int32), intent(in) :: best
        block_bound = 0
        if (factor > 0) block_bound = int(factor * (real(best, real32) / IMPACT_LEVELS), int32) + 8
    end function block_bound

    subroutine source_totals(s, q, factor, threshold, rare_everywhere)
        !! The largest score of each cell, and which cells may have a result:
        !! those that reach the threshold and may have all that is required.
        !! `factor(t)` is weight and idf of term t. Without `rare_everywhere`
        !! terms that may be rare are left out.
        type(source_t), intent(inout) :: s
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: factor(:)
        integer(int32), intent(in) :: threshold
        logical, intent(in) :: rare_everywhere
        integer(int64), allocatable :: units(:)
        integer(int64) :: everywhere
        integer(int32) :: bound
        integer :: t, c
        logical :: has_conditions
        has_conditions = any(q%group(:q%groups)%role == REQUIRED_GROUP)
        if (allocated(s%total)) deallocate (s%total, s%live)
        allocate (s%total(0:max(s%cells, 1) - 1), source=0_int32)
        allocate (s%live(0:max(s%cells, 1) - 1), source=.false.)
        allocate (units(0:merge(max(s%cells, 1) - 1, 0, has_conditions)), source=0_int64)
        everywhere = 0
        do t = 1, q%terms
            if (q%group(group_of(q, q%term(t)%unit))%role == EXCLUDED_GROUP) cycle
            select case (s%term(t)%kind)
            case (IN_BLOCKS)
                call add_blocks(s, s%term(t)%blocks, factor(t), q%term(t)%unit, has_conditions, units)
            case (MAYBE_RARE)
                if (.not. rare_everywhere) cycle
                everywhere = ibset(everywhere, q%term(t)%unit)
                s%total = s%total + block_bound(factor(t), IMPACT_LEVELS)
            case (RARE)
                call add_rare(s, s%term(t), factor(t), q%term(t)%unit, has_conditions, units)
            end select
        end do
        bound = max(threshold, 1_int32)
        do c = 0, s%cells - 1
            s%live(c) = s%total(c) >= bound .and. s%passes(c) /= NO_PAGE
        end do
        if (.not. has_conditions) return
        do c = 0, s%cells - 1
            if (s%live(c)) s%live(c) = meets_groups(q, ior(units(c), everywhere), .true.)
        end do
    end subroutine source_totals

    pure integer function group_of(q, unit) result(group)
        type(question_t), intent(in) :: q
        integer, intent(in) :: unit
        do group = 1, q%groups - 1
            if (q%group(group)%whole == unit) return
            if (unit >= q%group(group)%first_part .and. unit <= q%group(group)%last_part) return
        end do
    end function group_of

    pure subroutine add_blocks(s, blocks, factor, unit, has_conditions, units)
        type(source_t), intent(inout) :: s
        type(blocks_t), intent(in) :: blocks
        real(real32), intent(in) :: factor
        integer, intent(in) :: unit
        logical, intent(in) :: has_conditions
        integer(int64), intent(inout) :: units(0:)
        integer(int32) :: bound, best
        integer :: k, c, first, last
        first = 0
        c = -1
        best = 0
        do k = 1, blocks%n
            ! Two blocks can meet in a cell. It gets the larger of their bounds.
            last = blocks%last(k) / CELL
            bound = block_bound(factor, blocks%best(k))
            if (first == c) then
                if (bound > best) s%total(c) = s%total(c) + bound - best
                best = max(best, bound)
                first = first + 1
            end if
            if (last >= first) then
                s%total(first:last) = s%total(first:last) + bound
                if (has_conditions) units(first:last) = ibset(units(first:last), unit)
                best = bound
            end if
            c = last
            first = (blocks%last(k) + 1) / CELL
        end do
    end subroutine add_blocks

    pure subroutine add_rare(s, term, factor, unit, has_conditions, units)
        type(source_t), intent(inout) :: s
        type(source_term_t), intent(in) :: term
        real(real32), intent(in) :: factor
        integer, intent(in) :: unit
        logical, intent(in) :: has_conditions
        integer(int64), intent(inout) :: units(0:)
        integer(int32) :: best, bound
        integer :: k, c, before
        before = -1
        best = 0
        do k = 1, term%rare%postings%n
            c = term%rare%postings%page(k) / CELL
            bound = 0
            if (factor > 0) bound = int(factor * term%rare_impact(k), int32) + 1
            if (c /= before) best = 0
            if (bound > best) s%total(c) = s%total(c) + bound - best
            best = max(best, bound)
            if (has_conditions) units(c) = ibset(units(c), unit)
            before = c
        end do
    end subroutine add_rare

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

    subroutine source_possible(s, q, page, factor, units, bound)
        !! For a page: units and largest score by terms in blocks.
        type(source_t), intent(in) :: s
        type(question_t), intent(in) :: q
        integer(int32), intent(in) :: page
        real(real32), intent(in) :: factor(:)
        integer(int64), intent(out) :: units
        integer(int32), intent(out) :: bound
        integer :: t, k
        units = 0
        bound = 0
        do t = 1, q%terms
            if (s%term(t)%kind /= IN_BLOCKS) cycle
            k = block_with(s%term(t)%blocks, page)
            if (k == 0) cycle
            units = ibset(units, q%term(t)%unit)
            bound = bound + block_bound(factor(t), s%term(t)%blocks%best(k))
        end do
    end subroutine source_possible

    pure integer function block_with(blocks, page) result(k)
        !! The block that may have the page, or 0.
        type(blocks_t), intent(in) :: blocks
        integer(int32), intent(in) :: page
        integer :: low, middle
        low = 0
        k = blocks%n + 1
        do while (k - low > 1)
            middle = (low + k) / 2
            if (blocks%last(middle) >= page) then
                k = middle
            else
                low = middle
            end if
        end do
        if (k > blocks%n) k = 0
    end function block_with

    ! --- rare terms -----------------------------------------------------------------

    subroutine source_rare(s, t, index, scorer, text, bytes, ok)
        !! Looks for the term in the block that would have it.
        type(source_t), intent(inout) :: s
        integer, intent(in) :: t
        type(index_t), intent(in) :: index
        type(scorer_t), intent(in) :: scorer
        character(len=*), intent(in) :: text
        integer(int8), intent(in), contiguous :: bytes(:)
        logical, intent(out) :: ok
        integer(int64) :: place, pages, length
        logical :: found
        call rare_find(bytes, text, place, pages, length, found, ok)
        s%term(t)%kind = NO_TERM
        if (.not. ok .or. .not. found) return
        s%term(t)%kind = RARE
        if (.not. allocated(s%term(t)%rare)) allocate (s%term(t)%rare)
        call rare_read(bytes(place + 1:place + length), int(pages), int(index%pages), s%term(t)%rare, ok)
        if (ok) call block_impacts(scorer, index%lengths, s%term(t)%rare%postings, s%term(t)%rare_impact)
    end subroutine source_rare

    pure subroutine rare_find(bytes, text, at, pages, length, found, ok)
        integer(int8), intent(in), contiguous :: bytes(:)
        character(len=*), intent(in) :: text
        integer(int64), intent(out) :: at, pages, length
        logical, intent(out) :: found, ok
        integer(int64) :: place
        character(len=255) :: key
        integer :: shared, n, k
        found = .false.
        ok = .false.
        place = 0
        n = 0
        do while (place + 2 <= size(bytes, kind=int64))
            shared = iand(int(bytes(place + 1)), 255)
            k = iand(int(bytes(place + 2)), 255)
            place = place + 2
            if (shared > n .or. shared + k > len(key) .or. place + k > size(bytes, kind=int64)) return
            n = shared + k
            do k = shared + 1, n
                key(k:k) = char(iand(int(bytes(place + k - shared)), 255))
            end do
            place = place + n - shared
            call read_number(bytes, place, pages)
            call read_number(bytes, place, length)
            if (pages < 1 .or. pages >= BLOCK_MAX .or. length < 0 .or. length > size(bytes, kind=int64) - place) return
            at = place
            found = n == len(text)
            if (found) found = key(:n) == text
            ok = found
            if (found) return
            place = place + length
        end do
        ok = place == size(bytes, kind=int64)
    end subroutine rare_find

    subroutine rare_read(bytes, pages, pages_in_file, block, ok)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer, intent(in) :: pages, pages_in_file
        type(block_t), intent(inout) :: block
        logical, intent(out) :: ok
        integer(int64) :: place
        integer(int32) :: before
        integer :: k, f
        call block_reserve(block)
        block%postings%n = 0
        block%first(1) = 1
        place = 0
        before = -1
        do k = 1, pages
            call read_posting(bytes, place, block, before, ok)
            if (.not. ok) return
            before = block%postings%page(k)
        end do
        do f = 1, FIELDS
            block%postings%has(f) = any(block%postings%level(:pages, f) > 0)
        end do
        ok = before < pages_in_file
    end subroutine rare_read

end module fortsearch_sources
