module fortsearch_plan
    !! Which blocks a question needs, found without reading any, and how they are read.
    use iso_fortran_env, only: int8, int32, int64, real32
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT, STD_ERR_BUSY
    use fortsearch_index, only: index_t
    use fortsearch_question
    use fortsearch_scoring, only: scorer_t, inverse_frequency, IMPACT_LEVELS, BLOCK_MAX
    use fortsearch_sources
    use fortsearch_storage, only: block_reader_t, range_t
    implicit none
    private
    public :: plan_open, plan_first, plan_exact, want, fetch

    integer(int64), parameter :: GAP = 32768          ! bytes read in vain rather than asking twice

    type, public :: order_t
        !! Ranges for one round.
        integer :: n = 0
        integer(int64) :: bytes = 0
        type(range_t), allocatable :: range(:)
    end type order_t

    type, public :: lengths_t
        integer(int8), pointer, contiguous :: level(:, :) => null()
    end type lengths_t

    type, public :: plan_t
        type(scorer_t) :: scorer
        type(question_t) :: q
        integer :: most = 10                              ! hits
        integer(int64) :: eager_bytes = 2097152           ! as in `search`
        integer(int64) :: pages = 0
        type(source_t), allocatable :: source(:)          ! for each file
        type(lengths_t), allocatable :: lengths(:)        ! of the fields of all pages, for each file
        real(real32) :: factor(TERMS_IN_QUESTION) = 0     ! weight times idf
        integer(int32) :: threshold = 1                   ! at least `most` pages reach it
        logical :: is_deferred = .false.                  ! pages with rare terms are looked at in the second round
        logical :: has_phrase(UNITS_MAX) = .false.
        integer(int8), allocatable :: first(:), second(:) ! what was read in each round
        integer :: rounds = 0, requests = 0
        integer(int64) :: bytes = 0
    end type plan_t

contains

    subroutine plan_open(p, indexes, status)
        !! `p%q` and `p%most` are set.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(status_t), intent(out) :: status
        integer :: f, k
        logical :: ok
        if (allocated(p%source)) deallocate (p%source)
        allocate (p%source(size(indexes)))
        if (allocated(p%lengths)) deallocate (p%lengths)
        allocate (p%lengths(size(indexes)))
        p%pages = sum(indexes%pages)
        p%rounds = 0
        p%requests = 0
        p%bytes = 0
        p%has_phrase = .false.
        do k = 1, p%q%phrases
            p%has_phrase(p%q%phrase(k)%unit(:p%q%phrase(k)%n)) = .true.
        end do
        do f = 1, size(indexes)
            call source_open(p%source(f), indexes(f), p%q, ok)
            if (ok) call source_filter(p%source(f), indexes(f), p%q, ok)
            p%lengths(f)%level => indexes(f)%lengths
            if (ok) cycle
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(indexes(f)%name))
            return
        end do
    end subroutine plan_open

    subroutine plan_factors(p, highest, lowest)
        !! Weight times idf by the pages with one of the forms of a word. While
        !! the numbers of rare terms are not known, the largest and the
        !! smallest value that it can have.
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
                case (MAYBE_RARE)
                    more(u) = more(u) + BLOCK_MAX - 1
                case (RARE)
                    known(u) = known(u) + p%source(f)%term(t)%rare%postings%n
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

    subroutine plan_first(p, indexes, order, most_bytes, status)
        !! The first round: blocks of all cells that may have a result, and
        !! the records of rare terms.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(order_t), intent(inout) :: order
        integer(int64), intent(in) :: most_bytes
        type(status_t), intent(out) :: status
        real(real32) :: lowest(TERMS_IN_QUESTION)
        integer(int64) :: bytes
        integer :: f, t
        logical :: has_rare
        call plan_factors(p, p%factor, lowest)
        call find_threshold(p, lowest)
        has_rare = .false.
        do f = 1, size(p%source)
            has_rare = has_rare .or. any(p%source(f)%term(:p%q%terms)%kind == MAYBE_RARE)
        end do
        p%is_deferred = .false.
        call mark(p, bytes)
        if (has_rare .and. p%q%phrases == 0 .and. bytes > p%eager_bytes) then
            p%is_deferred = .true.
            call mark(p, bytes)
        end if
        if (bytes > most_bytes) then
            status = status_fail(STD_ERR_BUSY, 'the words of the question are too frequent')
            return
        end if
        order%n = 0
        order%bytes = 0
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                associate (term => p%source(f)%term(t))
                    if (term%kind == MAYBE_RARE) then
                        call want(order, indexes(f), term%rare_place, term%rare_length, 0_int64, term%rare_at)
                    else if (term%kind == IN_BLOCKS) then
                        call want_blocks(order, indexes(f), term, p%has_phrase(p%q%term(t)%unit))
                    end if
                end associate
            end do
        end do
    end subroutine plan_first

    subroutine plan_exact(p, indexes, status)
        !! After the first round the rare terms and with them all scores are
        !! known. Only cells that were planned can still have a result.
        type(plan_t), intent(inout) :: p
        type(index_t), intent(in) :: indexes(:)
        type(status_t), intent(out) :: status
        real(real32) :: lowest(TERMS_IN_QUESTION)
        integer :: f, t
        logical :: ok
        do f = 1, size(p%source)
            do t = 1, p%q%terms
                if (p%source(f)%term(t)%kind /= MAYBE_RARE) cycle
                associate (term => p%source(f)%term(t), text => p%q%term(t)%text(:p%q%term(t)%n))
                    call source_rare(p%source(f), t, indexes(f), p%scorer, text, &
                        p%first(term%rare_at + 1:term%rare_at + term%rare_length), ok)
                end associate
                if (ok) cycle
                status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged: '//trim(indexes(f)%name))
                return
            end do
        end do
        call plan_factors(p, p%factor, lowest)
        call find_threshold(p, p%factor)
        do f = 1, size(p%source)
            p%source(f)%planned = p%source(f)%live
            call source_totals(p%source(f), p%q, p%factor, p%threshold, .false.)
            p%source(f)%live = p%source(f)%live .and. p%source(f)%planned
        end do
    end subroutine plan_exact

    subroutine find_threshold(p, factor)
        !! The best page of a block has nearly the largest impact noted for the
        !! block. So if one term is enough, the number of blocks with a high
        !! one tells a score that at least as many pages reach.
        type(plan_t), intent(inout) :: p
        real(real32), intent(in) :: factor(:)
        integer(int64) :: with_best(0:IMPACT_LEVELS), total
        integer :: t, f, b
        p%threshold = 1
        if (p%q%phrases > 0 .or. any(p%q%group(:p%q%groups)%role == EXCLUDED_GROUP)) return
        do t = 1, p%q%terms
            if (.not. meets_groups(p%q, ibset(0_int64, p%q%term(t)%unit), .true.)) cycle
            with_best = 0
            do f = 1, size(p%source)
                if (p%source(f)%term(t)%kind == IN_BLOCKS) call count_blocks(p%source(f), t, with_best)
            end do
            total = 0
            do b = IMPACT_LEVELS, 1, -1
                total = total + with_best(b)
                if (total < p%most) cycle
                p%threshold = max(p%threshold, int(factor(t) * (real(b - 1, real32) / IMPACT_LEVELS), int32) - 8)
                exit
            end do
        end do
    end subroutine find_threshold

    pure subroutine count_blocks(s, t, with_best)
        !! Only blocks all of whose pages pass the filter.
        type(source_t), intent(in) :: s
        integer, intent(in) :: t
        integer(int64), intent(inout) :: with_best(0:)
        integer :: k, first
        first = 0
        associate (blocks => s%term(t)%blocks)
            do k = 1, blocks%n
                if (all(s%passes(first / CELL:blocks%last(k) / CELL) == ALL_PAGES)) &
                    with_best(blocks%best(k)) = with_best(blocks%best(k)) + 1
                first = blocks%last(k) + 1
            end do
        end associate
    end subroutine count_blocks

    subroutine mark(p, bytes)
        !! Marks the blocks that cells with a possible result need, and counts their bytes.
        type(plan_t), intent(inout) :: p
        integer(int64), intent(out) :: bytes
        integer, allocatable :: next_live(:)
        integer :: f, t, k, c, first
        bytes = 0
        do f = 1, size(p%source)
            associate (s => p%source(f))
                call source_totals(s, p%q, p%factor, p%threshold, .not. p%is_deferred)
                allocate (next_live(0:s%cells))
                next_live(s%cells) = s%cells
                do c = s%cells - 1, 0, -1
                    next_live(c) = merge(c, next_live(c + 1), s%live(c))
                end do
                do t = 1, p%q%terms
                    if (s%term(t)%kind /= IN_BLOCKS) cycle
                    first = 0
                    do k = 1, s%term(t)%blocks%n
                        s%term(t)%needed(k) = next_live(first / CELL) <= s%term(t)%blocks%last(k) / CELL
                        first = s%term(t)%blocks%last(k) + 1
                    end do
                    bytes = bytes + sum(int(s%term(t)%blocks%length(:s%term(t)%blocks%n), int64), s%term(t)%needed)
                    if (p%has_phrase(p%q%term(t)%unit)) bytes = bytes + &
                        sum(int(s%term(t)%blocks%positions_length(:s%term(t)%blocks%n), int64), s%term(t)%needed)
                end do
                deallocate (next_live)
            end associate
        end do
    end subroutine mark

    ! --- reading --------------------------------------------------------------------

    subroutine want_blocks(order, index, term, with_positions)
        !! All blocks that are marked.
        type(order_t), intent(inout) :: order
        type(index_t), intent(in) :: index
        type(source_term_t), intent(inout) :: term
        logical, intent(in) :: with_positions
        integer :: k
        do k = 1, term%blocks%n
            if (term%needed(k)) call want(order, index, term%blocks%place(k), int(term%blocks%length(k), int64), GAP, term%at(k))
        end do
        if (.not. with_positions) return
        do k = 1, term%blocks%n
            if (term%needed(k)) call want(order, index, term%blocks%positions_place(k), &
                int(term%blocks%positions_length(k), int64), GAP, term%positions_at(k))
        end do
    end subroutine want_blocks

    subroutine want(order, index, place, length, gap, at)
        !! `at` is where the bytes will be in the answer. They join the range
        !! before them if it ends at most `gap` bytes in front of them.
        type(order_t), intent(inout) :: order
        type(index_t), intent(in) :: index
        integer(int64), intent(in) :: place, length, gap
        integer(int64), intent(out) :: at
        type(range_t), allocatable :: grown(:)
        integer(int64) :: behind
        if (.not. allocated(order%range)) allocate (order%range(64))
        if (order%n > 0) then
            associate (last => order%range(order%n))
                behind = place - last%first - last%length
                if (last%file == index%name .and. place >= last%first .and. behind + length <= 0) then
                    at = last%place + place - last%first        ! two hits in one frame
                    return
                end if
                if (last%file == index%name .and. behind >= 0 .and. behind <= gap) then
                    at = last%place + place - last%first
                    last%length = place + length - last%first
                    order%bytes = order%bytes + behind + length
                    return
                end if
            end associate
        end if
        if (order%n == size(order%range)) then
            allocate (grown(2 * order%n))
            grown(:order%n) = order%range
            call move_alloc(grown, order%range)
        end if
        order%n = order%n + 1
        order%range(order%n) = range_t(index%name, place, length, order%bytes)
        at = order%bytes
        order%bytes = order%bytes + length
    end subroutine want

    subroutine fetch(p, reader, order, bytes, status)
        !! One round, or none if nothing is missing.
        type(plan_t), intent(inout) :: p
        class(block_reader_t), intent(inout) :: reader
        type(order_t), intent(in) :: order
        integer(int8), allocatable, intent(inout) :: bytes(:)
        type(status_t), intent(out) :: status
        if (allocated(bytes)) deallocate (bytes)
        allocate (bytes(order%bytes))
        if (order%n == 0) return
        call reader%read(order%range(:order%n), bytes, status)
        p%rounds = p%rounds + 1
        p%requests = p%requests + order%n
        p%bytes = p%bytes + order%bytes
    end subroutine fetch

end module fortsearch_plan
