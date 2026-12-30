module fortsearch_single
    !! Pages with rare words whose other words were not worth reading in the
    !! first round, since only the records of the rare words told where they
    !! are. At most 127 for each rare word and file. Those that may be among
    !! the results get the missing blocks, and their texts, in the second round.
    use iso_fortran_env, only: int32, int64
    use fortsearch_best
    use fortsearch_index, only: index_t
    use fortsearch_plan
    use fortsearch_question
    use fortsearch_rank, only: work_t, rank_open, rank_page, passes_filter
    use fortsearch_sources
    implicit none
    private
    public :: single_find, single_rank

    type, public :: single_t
        integer :: n = 0
        type(found_t), allocatable :: item(:)         ! `score` is the most that is possible
    end type single_t

contains

    subroutine single_find(p, indexes, best, single, order, ok)
        !! Pages that may be better than the worst of the best ones.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        type(single_t), intent(inout) :: single
        type(order_t), intent(inout) :: order
        logical, intent(out) :: ok
        type(best_t) :: certain
        type(work_t), allocatable :: w
        integer(int32), allocatable :: pages(:)
        integer(int32) :: bar
        integer :: f, k, kept
        ok = .true.
        allocate (single%item(0))
        if (.not. p%is_deferred) return
        allocate (w)
        call best_open(certain, p%most)
        do k = 1, best%n
            call best_add(certain, best%item(k))
        end do
        do f = 1, size(p%source)
            call rank_open(w, p, f)
            call pages_with_rare(p, f, pages)
            do k = 1, size(pages)
                if (passes_filter(w, p, indexes(f), pages(k))) call consider(p, f, pages(k), certain, single)
            end do
        end do
        ok = w%ok
        bar = max(p%threshold, best_bar(certain))
        kept = 0
        do k = 1, single%n
            if (single%item(k)%score < bar) cycle
            kept = kept + 1
            single%item(kept) = single%item(k)
        end do
        single%n = kept
        call want_missing(p, indexes, single, order)
    end subroutine single_find

    subroutine pages_with_rare(p, f, pages)
        !! Sorted, each once, without those that were ranked already.
        type(plan_t), intent(in) :: p
        integer, intent(in) :: f
        integer(int32), allocatable, intent(out) :: pages(:)
        integer(int32) :: page
        integer :: t, k, j
        allocate (pages(0))
        do t = 1, p%q%terms
            if (p%source(f)%term(t)%kind /= RARE .or. p%q%term(t)%weight <= 0) cycle
            do k = 1, p%source(f)%term(t)%rare%postings%n
                page = p%source(f)%term(t)%rare%postings%page(k)
                if (p%source(f)%planned(page / CELL)) cycle
                j = count(pages < page)
                if (j < size(pages)) then
                    if (pages(j + 1) == page) cycle
                end if
                pages = [pages(:j), page, pages(j + 1:)]
            end do
        end do
    end subroutine pages_with_rare

    subroutine consider(p, f, page, certain, single)
        type(plan_t), intent(in) :: p
        integer, intent(in) :: f
        integer(int32), intent(in) :: page
        type(best_t), intent(inout) :: certain
        type(single_t), intent(inout) :: single
        type(found_t), allocatable :: grown(:)
        integer(int64) :: units, more
        integer(int32) :: score, bound
        integer :: t, k
        call source_possible(p%source(f), p%q, page, p%factor, more, bound)
        score = 0
        units = 0
        do t = 1, p%q%terms
            associate (term => p%source(f)%term(t))
                if (term%kind /= RARE) cycle
                k = findloc(term%rare%postings%page(:term%rare%postings%n), page, dim=1)
                if (k == 0) cycle
                score = score + int(p%factor(t) * term%rare_impact(k), int32)
                units = ibset(units, p%q%term(t)%unit)
            end associate
        end do
        if (.not. meets_groups(p%q, ior(units, more), .true.)) return
        if (meets_groups(p%q, units, .true.) .and. .not. any(p%q%group(:p%q%groups)%role == EXCLUDED_GROUP)) &
            call best_add(certain, found_t(score, f, page))
        if (single%n == size(single%item)) then
            allocate (grown(2 * single%n + 64))
            grown(:single%n) = single%item
            call move_alloc(grown, single%item)
        end if
        single%n = single%n + 1
        single%item(single%n) = found_t(score + bound, f, page)
    end subroutine consider

    subroutine want_missing(p, indexes, single, order)
        !! Blocks for these pages that the first round did not read. Their
        !! places are noted as negative numbers.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(single_t), intent(in) :: single
        type(order_t), intent(inout) :: order
        integer(int64) :: at
        integer :: t, k, b, f
        do t = 1, p%q%terms
            do k = 1, single%n
                f = single%item(k)%file
                associate (term => p%source(f)%term(t))
                    if (term%kind /= IN_BLOCKS) cycle
                    b = block_with(term%blocks, single%item(k)%page)
                    if (b == 0) cycle
                    if (term%needed(b)) cycle
                    call want(order, indexes(f), term%blocks%place(b), int(term%blocks%length(b), int64), 0_int64, at)
                    term%at(b) = -1 - at
                    term%needed(b) = .true.
                end associate
            end do
        end do
    end subroutine want_missing

    subroutine single_rank(p, single, at_single, best, at, blocks, ok)
        !! Joins these pages with the best ones. `at` is where their texts are.
        type(plan_t), intent(in) :: p
        type(single_t), intent(in) :: single
        integer(int64), intent(in) :: at_single(:)
        type(best_t), intent(inout) :: best
        integer(int64), allocatable, intent(inout) :: at(:)
        integer(int64), intent(inout) :: blocks
        logical, intent(out) :: ok
        type(best_t) :: joined
        type(work_t), allocatable :: w
        type(found_t), allocatable :: item(:)
        integer(int64), allocatable :: all_at(:)
        integer(int64) :: units
        integer(int32) :: score
        integer :: k, j, n
        ok = .true.
        call best_open(joined, p%most)
        allocate (w, item(best%n + single%n), all_at(best%n + single%n))
        n = best%n
        item(:n) = best%item(:n)
        all_at(:n) = at
        do k = 1, single%n
            if (w%file /= single%item(k)%file) call rank_open(w, p, single%item(k)%file)
            call rank_page(w, p, single%item(k)%page, score, units)
            if (.not. meets_groups(p%q, units, .false.) .or. score < 1) cycle
            n = n + 1
            item(n) = found_t(score, single%item(k)%file, single%item(k)%page)
            all_at(n) = at_single(k)
        end do
        ok = w%ok
        blocks = blocks + w%blocks
        do k = 1, n
            call best_add(joined, item(k))
        end do
        call best_sort(joined)
        deallocate (at)
        allocate (at(joined%n))
        do k = 1, joined%n
            do j = 1, n
                if (item(j)%file == joined%item(k)%file .and. item(j)%page == joined%item(k)%page) at(k) = all_at(j)
            end do
        end do
        best = joined
    end subroutine single_rank

end module fortsearch_single
