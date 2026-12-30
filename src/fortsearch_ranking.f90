module fortsearch_ranking
    !! The best pages of all files, found by several threads if it is worth it.
    !! The windows with the largest possible scores come first, so that most of
    !! the others need no look.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int32, int64
    use fortstd_parallel, only: parallel_do, parallel_threads, lock_t, lock_take, lock_give
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_best
    use fortsearch_index, only: index_t
    use fortsearch_plan, only: plan_t
    use fortsearch_rank, only: work_t, rank_cells, CELLS_MAX
    implicit none
    private
    public :: rank_all

    integer, parameter :: STEPS = 256                          ! of the possible score, to order the windows
    integer, parameter :: AT_ONCE = 4                          ! windows that a thread takes
    integer(int64), parameter :: BYTES_FOR_THREAD = 400000     ! below it a further thread costs more than it saves

    type :: window_t
        integer :: file = 0, first = 0, cells = 0
        integer(int32) :: possible = 0                         ! largest score there
    end type window_t

    type :: ranking_t
        !! What the threads share.
        type(plan_t), pointer :: plan => null()
        type(index_t), pointer :: indexes(:) => null()
        type(window_t), allocatable :: window(:)
        type(work_t), allocatable :: work(:)
        type(lock_t) :: lock
        integer(int32) :: bar = 1                              ! changed under the lock
    end type ranking_t

contains

    subroutine rank_all(plan, indexes, bar, best, blocks, status)
        !! At least `plan%most` pages reach `bar`, or it is 1.
        type(plan_t), intent(in), target :: plan
        type(index_t), intent(in), target :: indexes(:)
        integer(int32), intent(in) :: bar
        type(best_t), intent(inout) :: best
        integer(int64), intent(inout) :: blocks
        type(status_t), intent(out) :: status
        type(ranking_t), allocatable, target :: r
        integer :: k, j, threads
        integer(int64) :: items
        allocate (r)
        r%plan => plan
        r%indexes => indexes
        r%bar = bar
        allocate (r%work(max(1, parallel_threads(plan%reading%bytes, BYTES_FOR_THREAD))))
        call order_windows(r)
        items = (size(r%window) + AT_ONCE - 1) / AT_ONCE
        threads = max(1, int(min(items, size(r%work, kind=int64))))
        do k = 1, threads
            call best_open(r%work(k)%best, plan%most)
        end do
        call parallel_do(rank_some, items, threads, c_loc(r), uneven=.true.)
        call best_open(best, plan%most)
        do k = 1, threads
            if (.not. r%work(k)%ok) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
            blocks = blocks + r%work(k)%blocks
            do j = 1, r%work(k)%best%n
                call best_add(best, r%work(k)%best%item(j))
            end do
        end do
    end subroutine rank_all

    subroutine order_windows(r)
        !! By falling possible score, those below the bar left out.
        type(ranking_t), intent(inout) :: r
        type(window_t), allocatable :: window(:)
        integer :: begin(0:STEPS), f, k, n, s
        integer(int32) :: highest
        allocate (window(sum((r%plan%source%cells + CELLS_MAX - 1) / CELLS_MAX)))
        n = 0
        highest = 1
        do f = 1, size(r%indexes)
            associate (total => r%plan%source(f)%total, cells => r%plan%source(f)%cells)
                do k = 0, cells - 1, CELLS_MAX
                    window(n + 1) = window_t(f, k, min(CELLS_MAX, cells - k), maxval(total(k:min(k + CELLS_MAX, cells) - 1)))
                    if (window(n + 1)%possible < r%bar) cycle
                    n = n + 1
                    highest = max(highest, window(n)%possible)
                end do
            end associate
        end do
        highest = highest / STEPS + 1
        begin = 0
        do k = 1, n
            s = STEPS - window(k)%possible / highest             ! from 1
            begin(s) = begin(s) + 1
        end do
        do s = 1, STEPS
            begin(s) = begin(s) + begin(s - 1)
        end do
        allocate (r%window(n))
        do k = 1, n
            s = STEPS - window(k)%possible / highest - 1
            begin(s) = begin(s) + 1
            r%window(begin(s)) = window(k)
        end do
    end subroutine order_windows

    recursive subroutine rank_some(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(ranking_t), pointer :: r
        integer(int32) :: bar
        integer :: k
        call c_f_pointer(context, r)
        associate (w => r%work(thread))
            call lock_take(r%lock)
            r%bar = max(r%bar, best_bar(w%best))
            bar = r%bar
            call lock_give(r%lock)
            do k = int(item - 1) * AT_ONCE + 1, min(int(item) * AT_ONCE, size(r%window))
                if (r%window(k)%possible < max(bar, best_bar(w%best))) cycle
                associate (window => r%window(k))
                    call rank_cells(w, r%plan, r%indexes(window%file), window%file, window%first, window%cells, bar)
                end associate
            end do
        end associate
    end subroutine rank_some

end module fortsearch_ranking
