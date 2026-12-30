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
    !! the texts of the best pages with all its words are looked at, in further
    !! rounds until enough of them have it.
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_FORMAT
    use fortstd_system, only: time_steady
    use fortsearch_best
    use fortsearch_hits, only: hit_t, want_text, make_hit, page_meets
    use fortsearch_index, only: index_t
    use fortsearch_plan
    use fortsearch_question
    use fortsearch_ranking, only: rank_all
    use fortsearch_reading, only: fetch
    use fortsearch_scoring, only: SCORE_UNIT
    use fortsearch_storage, only: block_reader_t
    implicit none
    private
    public :: search

    integer, parameter, public :: HITS_MAX = 1000
    integer(int64), parameter :: USUAL_BYTES = 2147483648_int64
    integer(int64), parameter :: USUAL_EAGER = 2097152
    integer, parameter :: LOOKED_AT_MOST = 2000                ! pages whose texts are read for phrases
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

    type :: read_text_t
        integer :: file = 0
        integer(int32) :: page = 0
        integer :: round = 0                     ! in which it was read
        integer(int64) :: at = 0
    end type read_text_t

    type :: read_texts_t
        integer :: n = 0
        type(read_text_t), allocatable :: item(:)
    end type read_texts_t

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
            if (is_last) call want_texts(plan, indexes, best, texts, status)
            if (status%ok()) call fetch(plan%reading, reader, status)
            bytes = 4 * bytes
        end do
        answer%ranking_time = answer%ranking_time + time_steady() - begin
    end subroutine find_pages

    subroutine find_with_phrases(plan, indexes, reader, most, texts, best, answer, status)
        !! Looks at the texts of more pages than are wanted, until enough have
        !! the phrases or there are no others. Phrases of frequent words
        !! that are seldom side by side end after 2000 pages.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in), target :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        integer, intent(in) :: most
        type(read_texts_t), intent(inout) :: texts
        type(best_t), intent(inout) :: best
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
        type(best_t) :: some
        integer :: seen, k, t
        logical :: meets, ok
        plan%most = 2 * most + 10
        call best_open(best, most)
        seen = 0
        do
            call find_pages(plan, indexes, reader, texts, some, answer, status)
            if (status%ok()) call read_missing(plan, indexes, reader, some, texts, status)
            if (.not. status%ok()) return
            do k = seen + 1, some%n
                if (best%n == most) return
                t = place_of(texts, some%item(k))
                associate (page => some%item(k), text => texts%item(t))
                    call page_meets(indexes(page%file), page%page, plan%q, plan%reading%round(text%round)%bytes, text%at, &
                        meets, ok)
                    if (.not. ok) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
                    if (.not. ok) return
                    if (meets) call best_add(best, page)
                end associate
            end do
            if (some%n < plan%most) return
            answer%is_complete = plan%most < LOOKED_AT_MOST
            if (.not. answer%is_complete) return
            seen = some%n
            plan%most = min(4 * plan%most, LOOKED_AT_MOST)
        end do
    end subroutine find_with_phrases

    ! --- texts ------------------------------------------------------------------------

    pure integer function place_of(texts, page) result(k)
        !! Behind the last one if the text was not asked for.
        type(read_texts_t), intent(in) :: texts
        type(found_t), intent(in) :: page
        do k = 1, texts%n
            if (texts%item(k)%page == page%page .and. texts%item(k)%file == page%file) return
        end do
    end function place_of

    subroutine want_texts(plan, indexes, best, texts, status)
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        type(read_texts_t), intent(inout) :: texts
        type(status_t), intent(out) :: status
        type(read_text_t), allocatable :: grown(:)
        integer(int64) :: at
        integer :: k
        logical :: ok
        allocate (grown(texts%n + best%n))
        if (texts%n > 0) grown(:texts%n) = texts%item(:texts%n)
        call move_alloc(grown, texts%item)
        do k = 1, best%n
            associate (page => best%item(k))
                if (place_of(texts, page) <= texts%n) cycle
                call want_text(plan%reading, indexes(page%file), page%page, at, ok)
                if (.not. ok) then
                    status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(indexes(page%file)%name))
                    return
                end if
                texts%n = texts%n + 1
                texts%item(texts%n) = read_text_t(page%file, page%page, plan%reading%rounds + 1, at)
            end associate
        end do
    end subroutine want_texts

    subroutine read_missing(plan, indexes, reader, best, texts, status)
        !! The texts of the best pages that no round has read. Sorts the pages.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(best_t), intent(inout) :: best
        type(read_texts_t), intent(inout) :: texts
        type(status_t), intent(out) :: status
        call best_sort(best)
        call want_texts(plan, indexes, best, texts, status)
        if (status%ok()) call fetch(plan%reading, reader, status)
    end subroutine read_missing

    subroutine make_hits(plan, indexes, best, texts, answer, status)
        type(plan_t), intent(in) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        type(read_texts_t), intent(in) :: texts
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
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
                call make_hit(hit, indexes(page%file), plan%q, plan%factor, plan%reading%round(text%round)%bytes, text%at, ok)
            end associate
            if (ok) cycle
            status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
            return
        end do
    end subroutine make_hits

end module fortsearch_search
