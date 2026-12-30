module fortsearch_plan
    !! Which blocks a question needs, as far as is known without reading them.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_index, only: index_t
    use fortsearch_lists, only: LAYERS
    use fortsearch_question
    use fortsearch_reading, only: reading_t, want
    use fortsearch_scoring, only: inverse_frequency, make_scores, IMPACT_LEVELS
    use fortsearch_short, only: LONG_LIST
    use fortsearch_sources
    implicit none
    private
    public :: plan_open, plan_bounds, plan_want_first, plan_know, plan_want

    integer(int64), parameter :: GAP = 32768          ! bytes read in vain rather than asking twice
    integer, parameter :: STEPS = 1024                ! of the score, to choose a level
    integer, parameter :: KNOWN_BLOCKS = 256          ! of upper layers of a term that are read at once

    type, public :: plan_t
        type(question_t) :: q
        integer :: most = 10                              ! pages to find
        integer(int64) :: eager_bytes = 0                 ! as in `search`
        integer(int64) :: pages = 0
        type(source_t), allocatable :: source(:)          ! for each file
        real(real32) :: factor(TERMS_IN_QUESTION) = 0     ! weight times idf
        integer(int32), allocatable :: score(:, :)        ! by level of the impact, from 0, and term
        integer(int32) :: threshold = 1                   ! at least `most` pages reach it
        logical :: has_conditions = .false.               ! required or excluded words
        logical :: has_short = .false.                    ! there may be short lists that were not read
        type(reading_t) :: reading
    end type plan_t

contains

    subroutine plan_open(p, indexes, status)
        !! `p%q` and `p%most` are set.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(status_t), intent(out) :: status
        integer :: f
        logical :: ok
        allocate (p%source(size(indexes)), p%score(0:IMPACT_LEVELS, p%q%terms))
        p%pages = sum(indexes%pages)
        p%has_conditions = any(p%q%group(:p%q%groups)%role /= OPTIONAL_GROUP)
        do f = 1, size(indexes)
            call source_open(p%source(f), indexes(f), p%q, ok)
            if (ok) call source_filter(p%source(f), indexes(f), p%q, ok)
            if (.not. ok) then
                status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(indexes(f)%name))
                return
            end if
            p%has_short = p%has_short .or. any(p%source(f)%term%kind == MAYBE_SHORT)
        end do
    end subroutine plan_open

    subroutine plan_bounds(p)
        !! The threshold, and the largest score of the pages with each block.
        type(plan_t), intent(inout) :: p
        real(real32) :: lowest(TERMS_IN_QUESTION)
        integer :: f, t
        call plan_factors(p, p%factor, lowest)
        call find_threshold(p, lowest)
        do t = 1, p%q%terms
            call make_scores(p%factor(t), p%score(:, t))
        end do
        do f = 1, size(p%source)
            call source_bounds(p%source(f), p%q, p%score)
        end do
    end subroutine plan_bounds

    subroutine plan_factors(p, highest, lowest)
        !! Weight times idf by the pages with one of the forms of a word. As
        !! long as short lists are not read, the largest and the smallest
        !! value that it can have.
        type(plan_t), intent(in) :: p
        real(real32), intent(out) :: highest(TERMS_IN_QUESTION), lowest(TERMS_IN_QUESTION)
        integer(int64) :: known(0:UNITS_MAX), more(0:UNITS_MAX)
        integer :: f, t, u
        known = 0
        more = 0
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                u = p%q%term(t)%unit
                select case (p%source(f)%term(t)%kind)
                case (IN_BLOCKS)
                    known(u) = known(u) + p%source(f)%term(t)%blocks%pages
                case (MAYBE_SHORT)
                    more(u) = more(u) + LONG_LIST - 1
                end select
            end do
        end do
        highest = 0
        lowest = 0
        do t = 1, p%q%terms
            u = p%q%term(t)%unit
            highest(t) = p%q%term(t)%weight * inverse_frequency(p%pages, max(1_int64, known(u)))
            lowest(t) = p%q%term(t)%weight * inverse_frequency(p%pages, max(1_int64, known(u) + more(u)))
        end do
    end subroutine plan_factors

    ! --- a score that enough pages reach --------------------------------------------

    subroutine find_threshold(p, factor)
        !! If one term is enough, the noted impacts of its blocks tell a score
        !! that at least as many pages reach as are to be found.
        type(plan_t), intent(inout) :: p
        real(real32), intent(in) :: factor(:)
        integer(int64) :: pages(0:IMPACT_LEVELS), total
        integer(int32) :: score(0:IMPACT_LEVELS)
        integer :: t, f, b
        p%threshold = 1
        if (any(p%q%group(:p%q%groups)%role == EXCLUDED_GROUP)) return
        do t = 1, p%q%terms
            if (.not. p%q%term(t)%is_sought) cycle
            if (.not. meets_groups(p%q, ibset(0_int64, p%q%term(t)%unit), .true.)) cycle
            pages = 0
            do f = 1, size(p%source)
                call count_pages(p%source(f), t, pages)
            end do
            total = 0
            do b = IMPACT_LEVELS, 1, -1
                total = total + pages(b)
                if (total < p%most) cycle
                call make_scores(factor(t), score)
                p%threshold = max(p%threshold, score(b))
                exit
            end do
        end do
    end subroutine find_threshold

    pure subroutine count_pages(s, t, pages)
        !! By the smallest impact that they can have: one page of a block has
        !! the largest one of the block, the others that of the layer. Only
        !! blocks all of whose pages pass the filter count.
        type(source_t), intent(in) :: s
        integer, intent(in) :: t
        integer(int64), intent(inout) :: pages(0:)
        integer :: l, k
        if (s%term(t)%kind /= IN_BLOCKS) return
        associate (blocks => s%term(t)%blocks)
            do l = 1, LAYERS
                do k = blocks%begin(l), blocks%begin(l + 1) - 1
                    if (s%has_filter) then
                        if (any(s%passes(shiftr(blocks%first(k), 7):shiftr(blocks%last(k), 7)) /= ALL_PAGES)) cycle
                    end if
                    pages(blocks%best(k)) = pages(blocks%best(k)) + 1
                    pages(blocks%least(l)) = pages(blocks%least(l)) + blocks%count(k) - 1
                end do
            end do
        end associate
    end subroutine count_pages

    ! --- reading --------------------------------------------------------------------

    subroutine plan_want_first(p, indexes)
        !! The blocks for the first round: small upper layers, others with the
        !! best pages, and the blocks that may have a short list.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        integer :: f, t, l, k
        logical :: is_last
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                associate (term => p%source(f)%term(t))
                    if (term%kind == MAYBE_SHORT) &
                        call want(p%reading, indexes(f)%name, term%short_place, term%short_length, 0_int64, term%short_at)
                    if (term%kind /= IN_BLOCKS .or. p%q%units == 1) cycle
                    do l = 1, LAYERS - 1
                        if (term%blocks%begin(l + 1) > min(term%blocks%n, KNOWN_BLOCKS)) exit
                        term%to_know = term%blocks%begin(l + 1) - 1
                    end do
                    do k = 1, term%to_know
                        call want_block(p, indexes(f), term, k)
                    end do
                end associate
            end do
        end do
        call plan_want(p, indexes, merge(1, p%threshold, p%has_short), p%eager_bytes, is_last)
    end subroutine plan_want_first

    subroutine plan_know(p, indexes, status)
        !! After the first round: short lists and small upper layers are
        !! unpacked. Without short lists that may be there all scores are known.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(status_t), intent(out) :: status
        integer :: f, t
        logical :: ok
        if (p%reading%rounds == 0) return
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                associate (term => p%source(f)%term(t), bytes => p%reading%round(1)%bytes)
                    ok = .true.
                    if (term%kind == MAYBE_SHORT) then
                        call source_short(term, indexes(f), &
                            bytes(term%short_at + 1:term%short_at + term%short_length), ok)
                    else if (term%to_know > term%known) then
                        call source_know(term, term%to_know, bytes, ok)
                    end if
                end associate
                if (ok) cycle
                status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged: '//trim(indexes(f)%name))
                return
            end do
        end do
        p%has_short = .false.
        call plan_bounds(p)
    end subroutine plan_know

    subroutine plan_want(p, indexes, enough, bytes, is_last)
        !! The blocks with pages that may reach the score `enough`, if they
        !! were not read. If they have more than `bytes` only the best ones,
        !! and then it is not the last round for blocks.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        integer(int32), intent(in) :: enough
        integer(int64), intent(in) :: bytes
        logical, intent(out) :: is_last
        integer(int32) :: level
        integer :: f, t, k
        call choose_level(p, enough, bytes, level)
        is_last = level == enough
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                if (p%source(f)%term(t)%kind /= IN_BLOCKS) cycle
                associate (term => p%source(f)%term(t))
                    do k = 1, term%blocks%n
                        if (term%possible(k) >= level .and. term%round(k) == 0) call want_block(p, indexes(f), term, k)
                    end do
                end associate
            end do
        end do
    end subroutine plan_want

    subroutine want_block(p, index, term, k)
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: index
        type(source_term_t), intent(inout) :: term
        integer, intent(in) :: k
        term%round(k) = int(p%reading%rounds + 1, int8)
        call want(p%reading, index%name, term%blocks%place(k), int(term%blocks%length(k), int64), GAP, term%at(k))
    end subroutine want_block

    subroutine choose_level(p, enough, most, level)
        !! The lowest score from `enough` on whose blocks have at most `most` bytes.
        type(plan_t), intent(in) :: p
        integer(int32), intent(in) :: enough
        integer(int64), intent(in) :: most
        integer(int32), intent(out) :: level
        integer(int64) :: bytes(0:STEPS), total
        integer(int32) :: step
        integer :: f, t, k, s
        step = 0
        do f = 1, size(p%source)
            step = max(step, maxval(p%source(f)%total) - enough)
        end do
        step = step / STEPS + 1
        bytes = 0
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                if (p%source(f)%term(t)%kind /= IN_BLOCKS) cycle
                associate (term => p%source(f)%term(t))
                    do k = 1, term%blocks%n
                        if (term%possible(k) < enough .or. term%round(k) > 0) cycle
                        s = min(STEPS, (term%possible(k) - enough) / step)
                        bytes(s) = bytes(s) + term%blocks%length(k)
                    end do
                end associate
            end do
        end do
        level = enough
        total = sum(bytes)
        do s = 0, STEPS - 1
            if (total <= most .or. total == bytes(s)) exit
            total = total - bytes(s)
            level = enough + (s + 1) * step
        end do
    end subroutine choose_level

end module fortsearch_plan
