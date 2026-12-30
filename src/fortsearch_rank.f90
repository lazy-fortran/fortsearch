module fortsearch_rank
    !! The best pages of some cells of a file: MaxScore (Turtle, Flood 1995)
    !! in windows of 4096 pages. Terms that together cannot lift a page over
    !! the bar do not find pages, they only add to those found by the others.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortsearch_best
    use fortsearch_columns, only: column_group
    use fortsearch_index, only: index_t, is_removed
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_phrases, only: phrase_state_t, meets_phrases
    use fortsearch_plan, only: plan_t
    use fortsearch_postings, only: read_pages
    use fortsearch_question
    use fortsearch_scoring, only: postings_t, block_impacts, BLOCK_MAX
    use fortsearch_sources
    implicit none
    private
    public :: rank_open, rank_cells, passes_filter, load_block, rank_page

    integer, parameter, public :: WINDOW_CELLS = 32
    integer, parameter :: WINDOW = WINDOW_CELLS * CELL

    type, public :: term_state_t
        integer :: block = 1                   ! the first one that is not in front of the window
        integer :: loaded = 0
        integer(int32) :: bound = 0            ! in the window
        type(postings_t) :: postings
        integer(int32) :: score(BLOCK_MAX) = 0
    end type term_state_t

    type, public :: work_t
        !! Memory of one thread.
        type(term_state_t), allocatable :: term(:)
        type(phrase_state_t) :: phrases
        integer(int32) :: sum(0:WINDOW - 1) = 0
        integer(int64) :: units(0:WINDOW - 1) = 0
        integer(int64) :: touched(0:WINDOW / 64 - 1) = 0
        integer :: n = 0                       ! pages that may be a result
        integer(int32) :: page(WINDOW) = 0, score(WINDOW) = 0
        integer(int64) :: has(WINDOW) = 0      ! units
        type(best_t) :: best
        integer :: file = 0
        integer(int64) :: group(3) = -1        ! cells whose columns are read
        integer(int64) :: column(PACK_MAX, 3) = 0
        logical :: ok = .true.
        integer(int64) :: blocks = 0           ! that were read
    end type work_t

contains

    subroutine rank_open(w, p, file)
        !! Starts with a file, or with another part of it.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: file
        integer :: t
        if (.not. allocated(w%term)) allocate (w%term(TERMS_IN_QUESTION))
        w%file = file
        w%group = -1
        do t = 1, p%q%terms
            w%term(t)%block = 1
            w%term(t)%loaded = 0
        end do
        w%phrases%file = 0
    end subroutine rank_open

    subroutine rank_cells(w, p, index, first, last, bar)
        !! `bar` is the score that a page needs at least.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(index_t), intent(in) :: index
        integer, intent(in) :: first, last             ! cells
        integer(int32), intent(in) :: bar
        integer :: c, behind, t, terms, order(TERMS_IN_QUESTION), finding
        integer(int32) :: needed, rest(0:TERMS_IN_QUESTION)
        logical :: finds(TERMS_IN_QUESTION), has_driver
        call find_driver(p, w%file, finds, has_driver)
        do c = first, last, WINDOW_CELLS
            if (.not. w%ok) return
            behind = min(c + WINDOW_CELLS, last + 1)
            needed = max(bar, best_bar(w%best))
            if (.not. any(p%source(w%file)%live(c:behind - 1) .and. p%source(w%file)%total(c:behind - 1) >= needed)) cycle
            call find_bounds(w, p, c * CELL, behind * CELL - 1)
            call order_terms(w, p, needed, finds, has_driver, order, terms, finding, rest)
            if (finding == 0) cycle
            call find_pages(w, p, order(:finding), c, behind - 1, needed - rest(finding))
            do t = finding + 1, terms
                if (w%n == 0) exit
                call add_term(w, p, order(t), needed - rest(t))
            end do
            call keep_results(w, p, index)
        end do
    end subroutine rank_cells

    subroutine find_driver(p, file, finds, has_driver)
        !! If words are required, the terms of the rarest of them find the
        !! pages: its whole forms, and those of its rarest part.
        type(plan_t), intent(in) :: p
        integer, intent(in) :: file
        logical, intent(out) :: finds(:), has_driver
        integer(int64) :: pages(0:UNITS_MAX), cost, least
        integer :: t, g, u, part, best_part, best_group
        pages = 0
        do t = 1, p%q%terms
            u = p%q%term(t)%unit
            associate (term => p%source(file)%term(t))
                if (term%kind == IN_BLOCKS) pages(u) = pages(u) + term%blocks%pages
                if (term%kind == RARE) pages(u) = pages(u) + term%rare%postings%n
            end associate
        end do
        least = huge(least)
        best_group = 0
        best_part = -1
        do g = 1, p%q%groups
            associate (group => p%q%group(g))
                if (group%role /= REQUIRED_GROUP) cycle
                cost = pages(group%whole)
                part = -1
                if (group%last_part >= group%first_part) then
                    part = group%first_part - 1 + minloc(pages(group%first_part:group%last_part), dim=1)
                    cost = cost + pages(part)
                end if
                if (cost >= least) cycle
                least = cost
                best_group = g
                best_part = part
            end associate
        end do
        finds = .false.
        has_driver = best_group > 0
        if (.not. has_driver) return
        do t = 1, p%q%terms
            finds(t) = p%q%term(t)%unit == p%q%group(best_group)%whole .or. p%q%term(t)%unit == best_part
        end do
    end subroutine find_driver

    subroutine find_bounds(w, p, first, last)
        !! The largest score of each term in the pages first to last, -1 if it
        !! has none there.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: first, last
        integer :: t, k
        do t = 1, p%q%terms
            associate (term => p%source(w%file)%term(t), state => w%term(t))
                state%bound = -1
                select case (term%kind)
                case (IN_BLOCKS)
                    do while (state%block <= term%blocks%n)
                        if (term%blocks%last(state%block) >= first) exit
                        state%block = state%block + 1
                    end do
                    do k = state%block, term%blocks%n
                        state%bound = max(state%bound, block_bound(p%factor(t), term%blocks%best(k)))
                        if (term%blocks%last(k) >= last) exit
                    end do
                case (RARE)
                    do k = 1, term%rare%postings%n
                        if (term%rare%postings%page(k) < first .or. term%rare%postings%page(k) > last) cycle
                        state%bound = max(state%bound, int(p%factor(t) * term%rare_impact(k), int32) + 1)
                    end do
                end select
            end associate
        end do
    end subroutine find_bounds

    subroutine order_terms(w, p, needed, finds, has_driver, order, terms, finding, rest)
        !! The first `finding` terms find pages. `rest(k)` is the most that the
        !! terms behind the k-th can add.
        type(work_t), intent(in) :: w
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: needed
        logical, intent(in) :: finds(:), has_driver
        integer, intent(out) :: order(:), terms, finding
        integer(int32), intent(out) :: rest(0:)
        integer :: t, k
        logical :: before
        terms = 0
        do t = 1, p%q%terms
            if (w%term(t)%bound < 0) cycle
            k = terms
            do while (k > 0)
                before = w%term(order(k))%bound >= w%term(t)%bound
                if (has_driver) then
                    if (finds(t) .neqv. finds(order(k))) before = finds(order(k))
                end if
                if (before) exit
                order(k + 1) = order(k)
                k = k - 1
            end do
            order(k + 1) = t
            terms = terms + 1
        end do
        rest(terms) = 0
        do k = terms, 1, -1
            rest(k - 1) = rest(k) + w%term(order(k))%bound
        end do
        if (has_driver) then
            finding = count(finds(order(:terms)))
            if (rest(0) < needed) finding = 0
        else
            finding = terms
            do while (finding > 0)
                if (rest(finding - 1) >= needed) exit
                finding = finding - 1
            end do
        end if
    end subroutine order_terms

    subroutine load_block(p, file, t, block, state, blocks, ok)
        !! Pages and scores of a block, or of a rare term.
        type(plan_t), intent(in) :: p
        integer, intent(in) :: file, t, block
        type(term_state_t), intent(inout) :: state
        integer(int64), intent(inout) :: blocks
        logical, intent(inout) :: ok
        real(real32) :: impact(BLOCK_MAX)
        integer(int64) :: place
        integer(int32) :: before
        integer :: n
        logical :: is_good
        if (state%loaded == block) return
        state%loaded = block
        associate (term => p%source(file)%term(t))
            if (term%kind == RARE) then
                state%postings = term%rare%postings
                state%score = int(p%factor(t) * term%rare_impact, int32)
                return
            end if
            n = BLOCK_MAX
            if (block == term%blocks%n) n = int(term%blocks%pages - int(block - 1, int64) * BLOCK_MAX)
            before = -1
            if (block > 1) before = term%blocks%last(block - 1)
            place = term%at(block)
            if (place >= 0) then
                call read_pages(p%first, place, before, n, state%postings, is_good)
            else
                place = -1 - place
                call read_pages(p%second, place, before, n, state%postings, is_good)
            end if
            blocks = blocks + 1
            if (is_good) is_good = state%postings%page(n) == term%blocks%last(block)
            if (.not. is_good) then
                ok = .false.
                state%postings%n = 0
                return
            end if
        end associate
        call block_impacts(p%scorer, p%lengths(file)%level, state%postings, impact)
        state%score = int(p%factor(t) * impact, int32)
    end subroutine load_block

    subroutine find_pages(w, p, order, first, last, needed)
        !! The pages in the cells first to last that reach `needed` by these terms.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: order(:), first, last
        integer(int32), intent(in) :: needed
        integer :: j, k, begin, page, i
        integer(int64) :: bits
        begin = first * CELL
        do j = 1, size(order)
            call add_to_sums(w, p, order(j), begin, (last + 1) * CELL - 1)
        end do
        w%n = 0
        associate (live => p%source(w%file)%live)
            do k = 0, WINDOW / 64 - 1
                bits = w%touched(k)
                if (bits == 0) cycle
                w%touched(k) = 0
                do while (bits /= 0)
                    i = 64 * k + trailz(bits)
                    bits = ibclr(bits, trailz(bits))
                    page = begin + i
                    if (w%sum(i) >= needed .and. live(page / CELL)) then
                        w%n = w%n + 1
                        w%page(w%n) = page
                        w%score(w%n) = w%sum(i)
                        w%has(w%n) = w%units(i)
                    end if
                    w%sum(i) = 0
                    w%units(i) = 0
                end do
            end do
        end associate
    end subroutine find_pages

    subroutine add_to_sums(w, p, t, begin, last)
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: t, begin, last
        integer :: b, k, i, blocks, unit
        blocks = 1
        if (p%source(w%file)%term(t)%kind == IN_BLOCKS) blocks = p%source(w%file)%term(t)%blocks%n
        unit = p%q%term(t)%unit
        do b = merge(1, w%term(t)%block, blocks == 1), blocks
            if (p%source(w%file)%term(t)%kind == IN_BLOCKS) then
                ! A block without a live cell in the window was perhaps not read.
                if (.not. p%source(w%file)%term(t)%needed(b)) then
                    if (p%source(w%file)%term(t)%blocks%last(b) >= last) return
                    cycle
                end if
            end if
            call load_block(p, w%file, t, b, w%term(t), w%blocks, w%ok)
            associate (s => w%term(t))
                do k = 1, s%postings%n
                    i = s%postings%page(k) - begin
                    if (i < 0) cycle
                    if (i > last - begin) return
                    w%sum(i) = w%sum(i) + s%score(k)
                    w%units(i) = ibset(w%units(i), unit)
                    w%touched(shiftr(i, 6)) = ibset(w%touched(shiftr(i, 6)), iand(i, 63))
                end do
                if (s%postings%n == 0) return
                if (s%postings%page(s%postings%n) >= last) return
            end associate
        end do
    end subroutine add_to_sums

    subroutine add_term(w, p, t, needed)
        !! Adds a term to the pages found, and drops those below `needed`.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: t
        integer(int32), intent(in) :: needed
        integer :: k, b, i, kept, unit
        logical :: is_rare
        is_rare = p%source(w%file)%term(t)%kind == RARE
        unit = p%q%term(t)%unit
        b = 1
        if (.not. is_rare) b = w%term(t)%block
        i = 1
        kept = 0
        associate (s => w%term(t), blocks => p%source(w%file)%term(t)%blocks)
            do k = 1, w%n
                if (.not. is_rare) then
                    if (b <= blocks%n) then
                        do while (blocks%last(b) < w%page(k))
                            b = b + 1
                            i = 1
                            if (b > blocks%n) exit
                        end do
                    end if
                end if
                if (is_rare .or. b <= blocks%n) then
                    if (s%loaded /= b) call load_block(p, w%file, t, b, s, w%blocks, w%ok)
                    do while (i <= s%postings%n)
                        if (s%postings%page(i) >= w%page(k)) exit
                        i = i + 1
                    end do
                    if (i <= s%postings%n) then
                        if (s%postings%page(i) == w%page(k)) then
                            w%score(k) = w%score(k) + s%score(i)
                            w%has(k) = ibset(w%has(k), unit)
                        end if
                    end if
                end if
                if (w%score(k) < needed) cycle
                kept = kept + 1
                w%page(kept) = w%page(k)
                w%score(kept) = w%score(k)
                w%has(kept) = w%has(k)
            end do
        end associate
        w%n = kept
    end subroutine add_term

    subroutine keep_results(w, p, index)
        !! Conditions, filter and phrases for the pages that have the score.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(index_t), intent(in) :: index
        integer :: k
        logical :: has_conditions, meets
        has_conditions = any(p%q%group(:p%q%groups)%role /= OPTIONAL_GROUP)
        do k = 1, w%n
            if (w%score(k) < best_bar(w%best)) cycle
            if (has_conditions) then
                if (.not. meets_groups(p%q, w%has(k), .false.)) cycle
            end if
            if (.not. passes_filter(w, p, index, w%page(k))) cycle
            if (p%q%phrases > 0) then
                call meets_phrases(w%phrases, p%q, p%source(w%file), w%file, p%first, w%page(k), w%has(k), meets, w%ok)
                if (.not. meets) cycle
            end if
            call best_add(w%best, found_t(w%score(k), w%file, w%page(k)))
        end do
    end subroutine keep_results

    logical function passes_filter(w, p, index, page) result(passes)
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        integer :: c, k
        integer(int64) :: value
        c = page / CELL
        passes = .true.
        if (p%source(w%file)%passes(c) == ALL_PAGES) return
        if (p%source(w%file)%passes(c) == NO_PAGE) passes = .false.
        if (passes) passes = .not. is_removed(index, int(page, int64))
        if (passes .and. p%q%language /= 0) then
            call value_of(1)
            passes = value == p%q%language
        end if
        if (passes .and. (p%q%after > 0 .or. p%q%before < huge(0_int64))) then
            call value_of(2)
            passes = value * 60 >= p%q%after .and. value * 60 < p%q%before
        end if
        if (passes .and. p%q%sites > 0) then
            call value_of(3)
            passes = .false.
            do k = 1, p%q%sites
                passes = passes .or. (value >= p%source(w%file)%site_first(k) .and. value <= p%source(w%file)%site_last(k))
            end do
        end if

    contains

        subroutine value_of(which)
            integer, intent(in) :: which
            logical :: ok
            if (w%group(which) /= c) then
                w%group(which) = c
                select case (which)
                case (1)
                    call column_group(index%top, index%language, int(c, int64), w%column(:, which), ok)
                case (2)
                    call column_group(index%top, index%time, int(c, int64), w%column(:, which), ok)
                case default
                    call column_group(index%top, index%site, int(c, int64), w%column(:, which), ok)
                end select
                w%ok = w%ok .and. ok
            end if
            value = w%column(1 + mod(page, CELL), which)
        end subroutine value_of

    end function passes_filter

    subroutine rank_page(w, p, page, score, units)
        !! Score and units of one page. Pages of a file come by rising number.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: page
        integer(int32), intent(out) :: score
        integer(int64), intent(out) :: units
        integer :: t, b, k
        score = 0
        units = 0
        do t = 1, p%q%terms
            associate (term => p%source(w%file)%term(t), s => w%term(t))
                if (term%kind == NO_TERM) cycle
                b = 1
                if (term%kind == IN_BLOCKS) b = block_with(term%blocks, page)
                if (b == 0) cycle
                call load_block(p, w%file, t, b, s, w%blocks, w%ok)
                do k = 1, s%postings%n
                    if (s%postings%page(k) /= page) cycle
                    score = score + s%score(k)
                    units = ibset(units, p%q%term(t)%unit)
                    exit
                end do
            end associate
        end do
    end subroutine rank_page

end module fortsearch_rank
