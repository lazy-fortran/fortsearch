module fortsearch_search
    !! Answers a question from several index files.
    !!
    !!     call question_parse('some words', question)
    !!     call search(indexes, question, reader, answer, status, hits=10)
    !!
    !! The first round reads the blocks with the best pages of each word. The
    !! scores found tell which other blocks can still matter. These come with
    !! the texts of the best pages so far in the second round, if there are
    !! any, and texts that are still missing in the third one. With a phrase
    !! a further round reads which words are neighbours in the best pages with
    !! all of them, and the next ones texts, until enough pages have it.
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_FORMAT
    use fortstd_system, only: time_steady
    use fortsearch_best
    use fortsearch_hits, only: hit_t, make_hit, opened_t
    use fortsearch_index, only: index_t
    use fortsearch_pairs, only: wanted_pairs_t, wanted_pairs
    use fortsearch_terms, only: ANALYSES
    use fortsearch_plan
    use fortsearch_question
    use fortsearch_ranking, only: rank_all
    use fortsearch_reading, only: fetch
    use fortsearch_scoring, only: SCORE_UNIT
    use fortsearch_storage, only: block_reader_t
    use fortsearch_texts
    implicit none
    private
    public :: search

    integer, parameter, public :: HITS_MAX = 1000
    integer(int64), parameter, public :: USUAL_EAGER = 268435456      ! fewer make further rounds and spare nothing
    integer(int64), parameter :: USUAL_BYTES = 2147483648_int64
    integer, parameter :: TEXTS_MOST = 500                     ! that are read for phrases
    integer, parameter :: FILTERS_FIRST = 256, FILTERS_MOST = 16384       ! that are read for them in a round, and in all
    integer(int64), parameter :: LEAST_BYTES = 131072         ! of a further round

    type, public :: answer_t
        type(hit_t), allocatable :: hits(:)
        real(real32), allocatable :: weight(:)   ! of the terms of the question, for `hit_show`
        integer :: rounds = 0                    ! of reading
        integer :: requests = 0
        integer(int64) :: bytes = 0              ! that were read
        integer(int64) :: blocks = 0             ! of lists that were unpacked
        logical :: is_complete = .true.          ! false if there may be more pages with the phrases
        integer(int64) :: ranking_time = 0       ! nanoseconds until the pages were known, without their texts
    end type answer_t

contains

    subroutine search(indexes, question, reader, answer, status, hits, most_bytes, eager_bytes)
        !! A question whose words are so frequent that more than `most_bytes`
        !! would be read gets the status STD_ERR_BUSY and no hits. The first
        !! round reads about `eager_bytes` of the lists. More of them make a
        !! further round less likely.
        type(index_t), intent(in), target :: indexes(:)
        type(question_t), intent(in) :: question
        class(block_reader_t), intent(inout) :: reader
        type(answer_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: hits
        integer(int64), intent(in), optional :: most_bytes, eager_bytes
        type(plan_t), allocatable, target :: plan
        type(read_texts_t) :: texts
        type(best_t) :: best
        integer :: most
        allocate (answer%hits(0))
        allocate (plan)
        most = 10
        if (present(hits)) most = hits
        if (most < 1 .or. most > HITS_MAX) then
            status = status_fail(STD_ERR_ARGUMENT, 'number of hits')
            return
        end if
        plan%q = question
        plan%reading%most_bytes = USUAL_BYTES
        if (present(most_bytes)) plan%reading%most_bytes = most_bytes
        plan%eager_bytes = USUAL_EAGER
        if (present(eager_bytes)) plan%eager_bytes = eager_bytes
        call plan_open(plan, indexes, status)
        if (.not. status%ok()) return
        if (question%phrases > 0) then
            call find_with_phrases(plan, indexes, reader, most, texts, best, answer, status)
        else
            plan%most = most
            call find_pages(plan, indexes, reader, texts, best, answer, status)
        end if
        if (status%ok()) call read_missing(plan, indexes, reader, best, texts, status)
        if (status%ok()) call make_hits(plan, indexes, best, texts, answer, status)
        answer%weight = plan%factor
        answer%rounds = plan%reading%rounds
        answer%requests = plan%reading%requests
        answer%bytes = plan%reading%bytes
    end subroutine search

    subroutine find_pages(plan, indexes, reader, texts, best, answer, status)
        !! The best `plan%most` pages by the lists. A page with blocks that
        !! were not read has at least the score that the others give. So the
        !! worst of the best pages tells which other blocks can still matter.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in), target :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(read_texts_t), intent(inout) :: texts
        type(best_t), intent(inout) :: best
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
        integer(int64) :: begin, bytes
        integer(int32) :: bar
        logical :: is_last
        begin = time_steady()
        call plan_bounds(plan)
        if (plan%reading%rounds == 0) then
            call plan_want_first(plan, indexes)
            call fetch(plan%reading, reader, status)
            if (status%ok()) call plan_know(plan, indexes, status)
        end if
        bar = plan%threshold
        bytes = max(plan%eager_bytes, LEAST_BYTES)
        do
            if (status%ok()) call rank_all(plan, indexes, bar, best, answer%blocks, status)
            if (.not. status%ok()) return
            bar = max(bar, best_bar(best))
            call plan_want(plan, indexes, bar, bytes, is_last)
            if (plan%reading%wanted == 0) exit
            if (is_last .and. plan%q%phrases == 0) call want_texts(plan, indexes, best%item(:best%n), texts, status)
            if (status%ok()) call fetch(plan%reading, reader, status)
            bytes = 4 * bytes
        end do
        answer%ranking_time = answer%ranking_time + time_steady() - begin
    end subroutine find_pages

    subroutine find_with_phrases(plan, indexes, reader, most, texts, best, answer, status)
        !! Of the best pages with all words of the phrases their filters tell
        !! which ones may have the words side by side. The texts of these are
        !! looked at, until enough have the phrases or there are no others.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in), target :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        integer, intent(in) :: most
        type(read_texts_t), intent(inout) :: texts
        type(best_t), intent(inout) :: best
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
        type(best_t) :: some
        type(wanted_pairs_t) :: wanted(ANALYSES)
        type(found_t), allocatable :: likely_ones(:)
        logical, allocatable :: likely(:)
        integer :: seen, looked_at, k
        do k = 1, ANALYSES
            call wanted_pairs(plan%q, k, wanted(k))
        end do
        call best_open(best, most)
        plan%most = 2 * most + 10
        if (wanted(1)%n > 0) plan%most = max(plan%most, FILTERS_FIRST)
        seen = 0
        looked_at = 0
        do
            call find_pages(plan, indexes, reader, texts, some, answer, status)
            if (.not. status%ok()) return
            call best_sort(some)
            call find_likely(plan, indexes, reader, wanted, some%item(seen + 1:some%n), likely, status)
            if (.not. status%ok()) return
            likely_ones = pack(some%item(seen + 1:some%n), likely)
            call look_at(plan, indexes, reader, likely_ones, texts, looked_at, best, status)
            if (.not. status%ok() .or. best%n == most) return
            if (some%n < plan%most .or. plan%most == FILTERS_MOST .or. looked_at > TEXTS_MOST) then
                answer%is_complete = some%n < plan%most .and. looked_at <= TEXTS_MOST
                return
            end if
            seen = some%n
            plan%most = min(4 * plan%most, FILTERS_MOST)
        end do
    end subroutine find_with_phrases

    subroutine look_at(plan, indexes, reader, pages, texts, looked_at, best, status)
        !! Adds the pages whose texts have the phrases to the best ones, until
        !! there are enough. Each round reads more texts than the one before.
        !! `looked_at` counts them, and is above TEXTS_MOST if some were left out.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in), target :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(found_t), intent(in) :: pages(:)
        type(read_texts_t), intent(inout) :: texts
        integer, intent(inout) :: looked_at
        type(best_t), intent(inout) :: best
        type(status_t), intent(out) :: status
        logical, allocatable :: meets(:)
        integer :: first, last, before, k
        last = 0
        do while (last < size(pages))
            first = last + 1
            last = min(size(pages), last + min(max(2 * size(best%item) + 10, 3 * looked_at), TEXTS_MOST - looked_at))
            if (last < first) then
                looked_at = TEXTS_MOST + 1
                return
            end if
            before = texts%n
            call want_texts(plan, indexes, pages(first:last), texts, status)
            if (status%ok()) call fetch(plan%reading, reader, status)
            if (status%ok()) call check_phrases(plan, indexes, texts, before + 1, meets, status)
            if (.not. status%ok()) return
            looked_at = looked_at + last - first + 1
            do k = first, last
                if (meets(place_of(texts, pages(k)) - before)) call best_add(best, pages(k))
                if (best%n == size(best%item)) return
            end do
        end do
    end subroutine look_at

    subroutine read_missing(plan, indexes, reader, best, texts, status)
        !! The texts of the best pages that no round has read. Sorts the pages.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(best_t), intent(inout) :: best
        type(read_texts_t), intent(inout) :: texts
        type(status_t), intent(out) :: status
        call best_sort(best)
        call want_texts(plan, indexes, best%item(:best%n), texts, status)
        if (status%ok()) call fetch(plan%reading, reader, status)
    end subroutine read_missing

    subroutine make_hits(plan, indexes, best, texts, answer, status)
        type(plan_t), intent(in) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        type(read_texts_t), intent(in) :: texts
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
        type(opened_t) :: opened
        integer :: k, t
        logical :: ok
        deallocate (answer%hits)
        allocate (answer%hits(best%n))
        do k = 1, best%n
            t = place_of(texts, best%item(k))
            associate (hit => answer%hits(k), page => best%item(k), text => texts%item(t))
                hit%file = page%file
                hit%page = page%page
                hit%score = real(page%score, real64) * SCORE_UNIT
                call make_hit(hit, indexes(page%file), plan%q, plan%factor, plan%reading%round(text%round)%bytes, text%at, &
                    opened, ok)
            end associate
            if (ok) cycle
            status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
            return
        end do
    end subroutine make_hits

end module fortsearch_search
