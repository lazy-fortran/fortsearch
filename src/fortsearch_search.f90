module fortsearch_search
    !! Answers a question from several index files.
    !!
    !!     call question_parse('some words', question)
    !!     call search(indexes, question, reader, answer, status, hits=10)
    !!
    !! It reads at most twice: first the lists of the words, with positions if
    !! there are phrases, then the texts of the hits and what single pages
    !! with rare words still need.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortstd_parallel, only: parallel_do, parallel_threads, lock_t, lock_take, lock_give
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_FORMAT
    use fortsearch_best
    use fortsearch_hits, only: hit_t, want_text, make_hit
    use fortsearch_index, only: index_t
    use fortsearch_plan
    use fortsearch_question
    use fortsearch_rank
    use fortsearch_scoring, only: make_scorer, SCORE_UNIT
    use fortsearch_single, only: single_t, single_find, single_rank
    use fortsearch_sources, only: CELL
    use fortsearch_storage, only: block_reader_t
    implicit none
    private
    public :: search

    integer, parameter, public :: HITS_MAX = 1000
    integer(int64), parameter :: USUAL_BYTES = 2147483648_int64
    integer, parameter :: PIECE = 32 * WINDOW_CELLS            ! cells that a thread takes at once
    integer(int64), parameter :: BYTES_FOR_THREAD = 400000     ! below it a further thread costs more than it saves

    type, public :: answer_t
        type(hit_t), allocatable :: hits(:)
        real(real32), allocatable :: weight(:)   ! of the terms of the question, for `hit_show`
        integer :: rounds = 0                    ! of reading
        integer :: requests = 0
        integer(int64) :: bytes = 0              ! that were read
        integer(int64) :: blocks = 0             ! of lists that were unpacked
    end type answer_t

    type :: piece_t
        integer :: file = 0, first = 0, last = 0
    end type piece_t

    type :: ranking_t
        !! What the threads share.
        type(plan_t), pointer :: plan => null()
        type(index_t), pointer :: indexes(:) => null()
        type(piece_t), allocatable :: piece(:)
        type(work_t), allocatable :: work(:)
        type(lock_t) :: lock
        integer(int32) :: bar = 1                ! changed under the lock
    end type ranking_t

contains

    subroutine search(indexes, question, reader, answer, status, hits, most_bytes, eager_bytes)
        !! A question whose words are so frequent that more than `most_bytes`
        !! would be read gets the status STD_ERR_BUSY and no hits. Where rare
        !! words are is not known before the first round. If all pages that
        !! might have them need at most `eager_bytes` for their other words,
        !! these are read at once, otherwise in the second round.
        type(index_t), intent(in), target :: indexes(:)
        type(question_t), intent(in) :: question
        class(block_reader_t), intent(inout) :: reader
        type(answer_t), intent(out) :: answer
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: hits
        integer(int64), intent(in), optional :: most_bytes, eager_bytes
        type(plan_t), allocatable, target :: plan
        type(ranking_t), allocatable, target :: ranking
        type(order_t) :: order
        type(best_t) :: best
        integer(int64) :: limit
        allocate (answer%hits(0))
        allocate (plan, ranking)
        plan%q = question
        if (present(hits)) plan%most = hits
        if (plan%most < 1 .or. plan%most > HITS_MAX) then
            status = status_fail(STD_ERR_ARGUMENT, 'number of hits')
            return
        end if
        limit = USUAL_BYTES
        if (present(most_bytes)) limit = most_bytes
        if (present(eager_bytes)) plan%eager_bytes = eager_bytes
        call make_scorer(plan%scorer)
        call plan_open(plan, indexes, status)
        if (status%ok()) call plan_first(plan, indexes, order, limit, status)
        if (status%ok()) call fetch(plan, reader, order, plan%first, status)
        if (status%ok()) call plan_exact(plan, indexes, status)
        if (.not. status%ok()) return
        answer%weight = plan%factor
        ranking%plan => plan
        ranking%indexes => indexes
        call rank_all(ranking, best, answer%blocks, status)
        if (status%ok()) call finish(plan, indexes, reader, best, answer, status)
        answer%rounds = plan%rounds
        answer%requests = plan%requests
        answer%bytes = plan%bytes
    end subroutine search

    subroutine rank_all(r, best, blocks, status)
        !! The best pages of all files, in several threads if it is worth it.
        type(ranking_t), intent(inout), target :: r
        type(best_t), intent(inout) :: best
        integer(int64), intent(inout) :: blocks
        type(status_t), intent(out) :: status
        integer :: f, c, k, j, n, threads
        n = 0
        do f = 1, size(r%indexes)
            n = n + (r%plan%source(f)%cells + PIECE - 1) / PIECE
        end do
        allocate (r%piece(n))
        n = 0
        do f = 1, size(r%indexes)
            do c = 0, r%plan%source(f)%cells - 1, PIECE
                n = n + 1
                r%piece(n) = piece_t(f, c, min(c + PIECE, r%plan%source(f)%cells) - 1)
            end do
        end do
        r%bar = r%plan%threshold
        threads = min(n, parallel_threads(r%plan%bytes, BYTES_FOR_THREAD))
        threads = max(1, threads)
        allocate (r%work(threads))
        do k = 1, threads
            call best_open(r%work(k)%best, r%plan%most)
        end do
        call parallel_do(rank_piece, int(n, int64), threads, c_loc(r))
        call best_open(best, r%plan%most)
        do k = 1, threads
            if (.not. r%work(k)%ok) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
            blocks = blocks + r%work(k)%blocks
            do j = 1, r%work(k)%best%n
                call best_add(best, r%work(k)%best%item(j))
            end do
        end do
    end subroutine rank_all

    recursive subroutine rank_piece(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(ranking_t), pointer :: r
        integer(int32) :: bar
        integer :: c
        call c_f_pointer(context, r)
        associate (piece => r%piece(item), w => r%work(thread))
            if (w%file /= piece%file) call rank_open(w, r%plan, piece%file)
            do c = piece%first, piece%last, 4 * WINDOW_CELLS
                call lock_take(r%lock)
                r%bar = max(r%bar, best_bar(w%best))
                bar = r%bar
                call lock_give(r%lock)
                call rank_cells(w, r%plan, r%indexes(piece%file), c, min(c + 4 * WINDOW_CELLS - 1, piece%last), bar)
            end do
        end associate
    end subroutine rank_piece

    subroutine finish(plan, indexes, reader, best, answer, status)
        !! The second round.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(best_t), intent(inout) :: best
        type(answer_t), intent(inout) :: answer
        type(status_t), intent(out) :: status
        type(order_t) :: order
        type(single_t) :: single
        integer(int64), allocatable :: at(:), at_single(:)
        integer :: k
        logical :: ok
        call single_find(plan, indexes, best, single, order, ok)
        allocate (at(best%n), at_single(single%n))
        do k = 1, best%n
            if (ok) call want_text(order, indexes(best%item(k)%file), best%item(k)%page, at(k), ok)
        end do
        do k = 1, single%n
            if (ok) call want_text(order, indexes(single%item(k)%file), single%item(k)%page, at_single(k), ok)
        end do
        if (ok) call fetch(plan, reader, order, plan%second, status)
        if (.not. status%ok()) return
        if (ok) call single_rank(plan, single, at_single, best, at, answer%blocks, ok)
        if (ok) call make_hits(plan, indexes, best, at, answer, ok)
        if (.not. ok) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
    end subroutine finish

    subroutine make_hits(plan, indexes, best, at, answer, ok)
        type(plan_t), intent(in) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        integer(int64), intent(in) :: at(:)
        type(answer_t), intent(inout) :: answer
        logical, intent(out) :: ok
        integer :: k
        ok = .true.
        deallocate (answer%hits)
        allocate (answer%hits(best%n))
        do k = 1, best%n
            answer%hits(k)%file = best%item(k)%file
            answer%hits(k)%page = best%item(k)%page
            answer%hits(k)%score = real(best%item(k)%score, real64) * SCORE_UNIT
            call make_hit(answer%hits(k), indexes(best%item(k)%file), plan%q, plan%factor, plan%second, at(k), ok)
            if (.not. ok) return
        end do
    end subroutine make_hits

end module fortsearch_search
