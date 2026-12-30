module fortsearch_rank
    !! The best pages of a window by the blocks that were read: MaxScore
    !! (Turtle, Flood 1995). Each layer of a term is a list of its own, but a
    !! page has a term in one layer only. Lists that together cannot lift a
    !! page over the bar do not find pages, they only add to those found by
    !! the others.
    use iso_fortran_env, only: int32, int64
    use fortsearch_best
    use fortsearch_filter, only: filter_t, passes_filter
    use fortsearch_index, only: index_t
    use fortsearch_lists, only: LAYERS
    use fortsearch_plan, only: plan_t
    use fortsearch_postings, only: postings_t, BLOCK_MAX
    use fortsearch_question
    use fortsearch_sources
    implicit none
    private
    public :: rank_cells

    integer, parameter :: LISTS_MAX = LAYERS * TERMS_IN_QUESTION
    integer, parameter, public :: CELLS_MAX = 32           ! in a window
    integer, parameter :: PART = 64                        ! pages that are looked at together

    type :: list_t
        !! A layer of a term in the window.
        integer :: term = 0, layer = 1
        integer :: first = 0, last = 0                     ! blocks
        integer :: blocks = 0                              ! of these that can matter
        integer(int32) :: bound = 0
        logical :: finds = .false.
    end type list_t

    type, public :: work_t
        !! Memory of one thread.
        type(postings_t), allocatable :: held(:, :)        ! by layer and term the block unpacked last, scores for impacts
        integer, allocatable :: block(:, :)                ! which it is
        integer :: file = 0
        integer :: first = 0, last = 0                     ! pages of the window
        integer :: cells = 0
        logical :: is_live(CELLS_MAX) = .false.            ! may have a result
        integer(int32) :: rest(CELLS_MAX) = 0              ! what lists that were not added yet can add at most
        integer(int32) :: more(CELLS_MAX, TERMS_IN_QUESTION) = 0       ! the same for each term
        integer :: lists = 0
        type(list_t) :: list(LISTS_MAX)
        integer(int32), allocatable :: sum(:)              ! by page of the window: score so far, or 0 if it was dropped
        integer(int64), allocatable :: units(:)            ! only if the question has conditions
        logical, allocatable :: is_touched(:)              ! by part of the window
        integer :: n = 0                                   ! pages that may be a result
        integer, allocatable :: place(:)                   ! theirs in the window
        type(best_t) :: best
        type(filter_t) :: filter
        logical :: ok = .true.
        integer(int64) :: blocks = 0                       ! that were unpacked
    end type work_t

contains

    subroutine rank_cells(w, p, index, file, cell, cells, bar)
        !! Cells from 0. `bar` is the score that a page needs at least.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(index_t), intent(in) :: index
        integer, intent(in) :: file, cell, cells
        integer(int32), intent(in) :: bar
        integer(int32) :: needed
        integer :: finding, k
        if (.not. w%ok) return
        call window_open(w, p, file, cell, cells)
        needed = max(bar, best_bar(w%best))
        w%is_live(:cells) = p%source(file)%total(cell:cell + cells - 1) >= needed
        if (.not. any(w%is_live(:cells))) return
        call find_lists(w, p, needed)
        call order_lists(w, p, needed, finding)
        if (finding == 0) return
        if (p%has_conditions) w%units = 0
        do k = 1, finding
            call add_to_sums(w, p, w%list(k), needed)
        end do
        call find_rest(w, p%source(file), finding)
        call take_sums(w, p, needed)
        do k = finding + 1, w%lists
            if (w%n == 0) return
            call add_list(w, p, k, needed)
        end do
        call keep_results(w, p, index)
    end subroutine rank_cells

    subroutine window_open(w, p, file, cell, cells)
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: file, cell, cells
        integer :: pages
        w%first = shiftl(cell, p%source(file)%shift)
        w%last = w%first + shiftl(cells, p%source(file)%shift) - 1
        w%cells = cells
        if (w%file == file) return
        w%file = file
        w%filter%group = -1
        if (.not. allocated(w%held)) allocate (w%held(LAYERS, p%q%terms), w%block(LAYERS, p%q%terms))
        w%block = 0
        pages = shiftl(CELLS_MAX, p%source(file)%shift)
        if (allocated(w%sum)) then
            if (size(w%sum) >= pages) return
            deallocate (w%sum, w%units, w%is_touched, w%place)
        end if
        allocate (w%place(pages + 1))
        allocate (w%sum(0:pages - 1), source=0_int32)
        allocate (w%units(0:pages - 1), source=0_int64)
        allocate (w%is_touched(0:pages / PART - 1), source=.false.)
    end subroutine window_open

    ! --- lists of the window -----------------------------------------------------------

    subroutine find_lists(w, p, needed)
        !! Those with blocks that can lift a page to `needed`.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: needed
        type(list_t) :: list
        integer :: t, l, k
        w%lists = 0
        do t = 1, p%q%terms
            associate (term => p%source(w%file)%term(t))
                if (term%kind /= IN_BLOCKS) cycle
                do l = 1, LAYERS
                    if (term%blocks%begin(l + 1) == term%blocks%begin(l)) cycle
                    list = list_t(term=t, layer=l, first=first_block(term, l, w%first))
                    list%last = list%first - 1
                    do k = list%first, term%blocks%begin(l + 1) - 1
                        if (term%blocks%first(k) > w%last) exit
                        list%last = k
                        if (.not. can_matter(term, k, needed)) cycle
                        list%blocks = list%blocks + 1
                        list%bound = max(list%bound, p%score(term%blocks%best(k), t))
                    end do
                    if (list%blocks == 0) cycle
                    w%lists = w%lists + 1
                    w%list(w%lists) = list
                end do
            end associate
        end do
    end subroutine find_lists

    pure logical function can_matter(term, k, needed)
        !! A missing block of an excluded word matters, too.
        type(source_term_t), intent(in) :: term
        integer, intent(in) :: k
        integer(int32), intent(in) :: needed
        can_matter = term%possible(k) >= needed .and. (term%round(k) > 0 .or. term%is_excluded)
    end function can_matter

    subroutine order_lists(w, p, needed, finding)
        !! The first `finding` lists find the pages: those with the largest
        !! bounds, or those of a required word if they have fewer blocks.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: needed
        integer, intent(out) :: finding
        integer(int32) :: most(TERMS_IN_QUESTION), rest    ! of the lists of a term that come later
        integer :: blocks
        call mark_driver(w, p, blocks)
        call sort_lists(w, .false.)
        most(:p%q%terms) = 0
        rest = 0
        do finding = w%lists, 1, -1
            associate (list => w%list(finding))
                rest = rest + max(0, list%bound - most(list%term))
                most(list%term) = max(most(list%term), list%bound)
            end associate
            if (rest >= needed) exit
        end do
        if (finding == 0 .or. blocks >= sum(w%list(:finding)%blocks)) return
        call sort_lists(w, .true.)
        finding = count(w%list(:w%lists)%finds)
    end subroutine order_lists

    subroutine sort_lists(w, finding_first)
        type(work_t), intent(inout) :: w
        logical, intent(in) :: finding_first
        type(list_t) :: list
        logical :: is_before
        integer :: k, j
        do k = 2, w%lists
            list = w%list(k)
            do j = k - 1, 1, -1
                is_before = w%list(j)%bound >= list%bound
                if (finding_first .and. (list%finds .neqv. w%list(j)%finds)) is_before = w%list(j)%finds
                if (is_before) exit
                w%list(j + 1) = w%list(j)
            end do
            w%list(j + 1) = list
        end do
    end subroutine sort_lists

    subroutine mark_driver(w, p, least)
        !! The lists of the required word with the fewest blocks here: its
        !! whole forms, and those of its rarest part. `least` is their number.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(out) :: least
        integer :: blocks(0:UNITS_MAX), cost, k, g, u, part, whole, best_part
        least = huge(least)
        if (all(p%q%group(:p%q%groups)%role /= REQUIRED_GROUP)) return
        blocks = 0
        do k = 1, w%lists
            u = p%q%term(w%list(k)%term)%unit
            blocks(u) = blocks(u) + w%list(k)%blocks
        end do
        whole = -1
        best_part = -1
        do g = 1, p%q%groups
            associate (group => p%q%group(g))
                if (group%role /= REQUIRED_GROUP) cycle
                cost = blocks(group%whole)
                part = -1
                if (group%last_part >= group%first_part) then
                    part = group%first_part - 1 + minloc(blocks(group%first_part:group%last_part), dim=1)
                    cost = cost + blocks(part)
                end if
                if (cost >= least) cycle
                least = cost
                whole = group%whole
                best_part = part
            end associate
        end do
        do k = 1, w%lists
            u = p%q%term(w%list(k)%term)%unit
            w%list(k)%finds = u == whole .or. u == best_part
        end do
    end subroutine mark_driver

    pure subroutine find_rest(w, s, finding)
        !! For each cell what the lists behind the first `finding` ones can add.
        type(work_t), intent(inout) :: w
        type(source_t), intent(in) :: s
        integer, intent(in) :: finding
        integer :: k, t, c, begin
        logical :: is_new
        begin = shiftr(w%first, s%shift) - 1
        w%rest(:w%cells) = 0
        do k = finding + 1, w%lists                        ! by falling bound, so the first one of a term has the largest
            t = w%list(k)%term
            is_new = .true.
            do c = finding + 1, k - 1
                is_new = is_new .and. w%list(c)%term /= t
            end do
            if (.not. is_new) cycle
            do c = 1, w%cells
                w%more(c, t) = min(w%list(k)%bound, max(0, s%best(begin + c, t)))
                w%rest(c) = w%rest(c) + w%more(c, t)
            end do
        end do
    end subroutine find_rest

    ! --- blocks -----------------------------------------------------------------------

    subroutine hold_block(w, p, l, t, k)
        !! Pages and scores of block k of term t.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: l, t, k
        integer :: begin, i
        logical :: is_good
        if (w%block(l, t) == k) return
        w%block(l, t) = k
        associate (term => p%source(w%file)%term(t), held => w%held(l, t))
            held%n = term%blocks%count(k)
            if (k <= term%known) then
                begin = (k - 1) * BLOCK_MAX
                held%page(:held%n) = term%page(begin + 1:begin + held%n)
                held%impact(:held%n) = term%impact(begin + 1:begin + held%n)
            else
                call source_unpack(term, k, p%reading%round(term%round(k))%bytes, held, is_good)
                w%blocks = w%blocks + 1
                w%ok = w%ok .and. is_good
            end if
            do i = 1, held%n
                held%impact(i) = p%score(held%impact(i), t)
            end do
        end associate
    end subroutine hold_block

    subroutine add_to_sums(w, p, list, needed)
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(list_t), intent(in) :: list
        integer(int32), intent(in) :: needed
        integer :: b, k, i, first, behind
        do b = list%first, list%last
            if (.not. can_matter(p%source(w%file)%term(list%term), b, needed)) cycle
            call hold_block(w, p, list%layer, list%term, b)
            associate (held => w%held(list%layer, list%term))
                call part_in_window(w, held, first, behind)
                do k = first, behind - 1
                    i = held%page(k) - w%first
                    w%sum(i) = w%sum(i) + held%impact(k)
                    w%is_touched(i / PART) = .true.
                end do
                if (.not. p%has_conditions) cycle
                do k = first, behind - 1
                    i = held%page(k) - w%first
                    w%units(i) = ibset(w%units(i), p%q%term(list%term)%unit)
                end do
            end associate
        end do
    end subroutine add_to_sums

    subroutine take_sums(w, p, needed)
        !! The pages that can reach `needed`. Clears the other sums.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: needed
        integer(int32) :: enough
        integer :: k, i, c, begin, n
        w%n = 0
        do k = 0, size(w%is_touched) - 1
            if (.not. w%is_touched(k)) cycle
            w%is_touched(k) = .false.
            begin = k * PART
            c = shiftr(begin, p%source(w%file)%shift) + 1
            n = w%n
            if (w%is_live(c)) then
                enough = max(1, needed - w%rest(c))
                if (maxval(w%sum(begin:begin + PART - 1)) >= enough) then
                    do i = begin, begin + PART - 1
                        w%place(w%n + 1) = i
                        if (w%sum(i) >= enough) then
                            w%n = w%n + 1
                        else
                            w%sum(i) = 0
                        end if
                    end do
                end if
            end if
            if (w%n == n) w%sum(begin:begin + PART - 1) = 0
        end do
    end subroutine take_sums

    subroutine add_list(w, p, number, needed)
        !! Adds a list to the pages found. Behind the last one of its term
        !! those are dropped that cannot reach `needed` any more.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        integer, intent(in) :: number
        integer(int32), intent(in) :: needed
        integer :: k, i, kept, shift
        associate (list => w%list(number))
            if (p%source(w%file)%term(list%term)%is_excluded .or. w%n < list%blocks * BLOCK_MAX / 4) then
                call look_up(w, p, list, needed)
            else
                call add_where_found(w, p, list, needed)
            end if
            if (any(w%list(number + 1:w%lists)%term == list%term)) return
            w%rest(:w%cells) = w%rest(:w%cells) - w%more(:w%cells, list%term)
        end associate
        shift = p%source(w%file)%shift
        kept = 0
        do k = 1, w%n
            i = w%place(k)
            if (w%sum(i) + w%rest(shiftr(i, shift) + 1) < needed) then
                w%sum(i) = 0
            else if (w%sum(i) > 0) then
                kept = kept + 1
                w%place(kept) = i
            end if
        end do
        w%n = kept
    end subroutine add_list

    subroutine add_where_found(w, p, list, needed)
        !! All postings of the list, which are not many more than the pages.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(list_t), intent(in) :: list
        integer(int32), intent(in) :: needed
        integer :: b, k, i, first, behind, unit
        unit = p%q%term(list%term)%unit
        do b = list%first, list%last
            if (.not. can_matter(p%source(w%file)%term(list%term), b, needed)) cycle
            call hold_block(w, p, list%layer, list%term, b)
            associate (held => w%held(list%layer, list%term))
                call part_in_window(w, held, first, behind)
                do k = first, behind - 1
                    i = held%page(k) - w%first
                    w%sum(i) = w%sum(i) + merge(held%impact(k), 0, w%sum(i) > 0)
                end do
                if (.not. p%has_conditions) cycle
                do k = first, behind - 1
                    i = held%page(k) - w%first
                    if (w%sum(i) > 0) w%units(i) = ibset(w%units(i), unit)
                end do
            end associate
        end do
    end subroutine add_where_found

    subroutine look_up(w, p, list, needed)
        !! Looks for each page. If an excluded word may be in a block that was
        !! not read, the page is dropped for now.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(list_t), intent(in) :: list
        integer(int32), intent(in) :: needed
        integer(int32) :: page
        integer :: k, b, i
        associate (term => p%source(w%file)%term(list%term))
            b = list%first
            i = 1
            do k = 1, w%n
                page = w%first + w%place(k)
                do while (b <= list%last)
                    if (term%blocks%last(b) >= page) exit
                    b = b + 1
                    i = 1
                end do
                if (b > list%last) return
                if (term%blocks%first(b) > page .or. .not. can_matter(term, b, needed)) cycle
                if (term%round(b) == 0) then
                    w%sum(w%place(k)) = 0
                    cycle
                end if
                call hold_block(w, p, list%layer, list%term, b)
                associate (held => w%held(list%layer, list%term), place => w%place(k))
                    call go_to(held%page(:held%n), page, i)
                    if (i > held%n .or. w%sum(place) == 0) cycle
                    if (held%page(i) /= page) cycle
                    w%sum(place) = w%sum(place) + held%impact(i)
                    w%units(place) = ibset(w%units(place), p%q%term(list%term)%unit)
                end associate
            end do
        end associate
    end subroutine look_up

    pure subroutine part_in_window(w, held, first, behind)
        !! The places first to behind - 1 of the block have pages of the window.
        type(work_t), intent(in) :: w
        type(postings_t), intent(in) :: held
        integer, intent(out) :: first, behind
        first = 1
        behind = held%n + 1
        if (held%n == 0) return
        if (held%page(1) < w%first) call go_to(held%page(:held%n), w%first, first)
        if (held%page(held%n) <= w%last) return
        behind = first
        call go_to(held%page(:held%n), w%last + 1, behind)
    end subroutine part_in_window

    pure subroutine go_to(page, wanted, i)
        !! From place `i` on to the first page that is not before the wanted one.
        integer(int32), intent(in), contiguous :: page(:)
        integer(int32), intent(in) :: wanted
        integer, intent(inout) :: i
        integer :: step, high
        step = 1
        high = i
        do while (high <= size(page))
            if (page(high) >= wanted) exit
            i = high + 1
            high = high + step
            step = 2 * step
        end do
        high = min(high, size(page) + 1)
        do while (i < high)
            step = (i + high) / 2
            if (page(step) < wanted) then
                i = step + 1
            else
                high = step
            end if
        end do
    end subroutine go_to

    ! --- results ------------------------------------------------------------------------

    subroutine keep_results(w, p, index)
        !! Conditions and filter for the pages that have the score. Clears the sums.
        type(work_t), intent(inout) :: w
        type(plan_t), intent(in) :: p
        type(index_t), intent(in) :: index
        type(found_t) :: found
        integer(int64) :: units
        integer :: k
        do k = 1, w%n
            associate (place => w%place(k))
                found = found_t(w%sum(place), w%file, w%first + place)
                units = w%units(place)
                w%sum(place) = 0
            end associate
            if (found%score < best_bar(w%best)) cycle
            if (p%has_conditions) then
                if (.not. meets_groups(p%q, units, .false.)) cycle
            end if
            if (passes_filter(w%filter, p%source(w%file), p%q, index, found%page)) call best_add(w%best, found)
        end do
        w%ok = w%ok .and. w%filter%ok
    end subroutine keep_results

end module fortsearch_rank
