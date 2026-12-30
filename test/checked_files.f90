module checked_files
    !! Index files of made pages, and their answers against the scores of all pages.
    use iso_fortran_env, only: int64, real64
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use layered_store
    use made_pages
    implicit none
    private
    public :: checks_begin, checks_end, build_files, open_all, close_all, merge_into, check_answers

    integer, parameter, public :: HITS = 10
    type(test_suite_t), public :: suite
    integer :: factor = 1

contains

    subroutine checks_begin(name)
        !! With an argument n: other random numbers and n times as many questions.
        character(len=*), intent(in) :: name
        character(len=20) :: argument
        call test_suite_init(suite, name)
        call random_init(command_argument_count() == 0, .false.)
        if (command_argument_count() == 0) return
        call get_command_argument(1, argument)
        read (argument, *) factor
    end subroutine checks_begin

    subroutine checks_end()
        call test_suite_summary(suite)
        call test_suite_exit(suite)
    end subroutine checks_end

    subroutine build_files(pages, s, first, index)
        !! File f has the pages from first(f) to first(f + 1) - 1.
        type(made_t), intent(in) :: pages(:)
        type(layered_t), intent(inout), target :: s
        integer, intent(in) :: first(:)
        type(index_t), allocatable, intent(out) :: index(:)
        type(builder_t), allocatable :: builder
        type(status_t) :: status
        integer :: f, p
        allocate (s%file(size(first) - 1))
        do f = 1, size(s%file)
            allocate (builder)
            call builder_open(builder, s%file(f))
            do p = first(f), first(f + 1) - 1
                call builder_add(builder, pages(p)%page)
            end do
            call builder_finish(builder, status)
            call test_assert(suite, status%ok(), 'building')
            deallocate (builder)
        end do
        call open_all(s, index)
    end subroutine build_files

    subroutine open_all(s, index)
        type(layered_t), intent(inout) :: s
        type(index_t), allocatable, intent(out) :: index(:)
        type(status_t) :: status
        integer :: f
        allocate (index(size(s%file)))
        do f = 1, size(index)
            call index_open(index(f), s, achar(48 + f), s%file(f)%n, status)
            call test_assert(suite, status%ok(), 'opening')
        end do
    end subroutine open_all

    subroutine close_all(index)
        type(index_t), allocatable, intent(inout) :: index(:)
        integer :: f
        do f = 1, size(index)
            call index_close(index(f))
        end do
        deallocate (index)
    end subroutine close_all

    subroutine merge_into(from, index, to, merged)
        type(layered_t), intent(inout) :: from
        type(index_t), intent(in) :: index(:)
        type(layered_t), intent(inout), target :: to
        type(index_t), allocatable, intent(out) :: merged(:)
        type(status_t) :: status
        if (allocated(to%file)) deallocate (to%file)
        allocate (to%file(1))
        call merge_indexes(index, from, to%file(1), status)
        call test_assert(suite, status%ok(), 'merging')
        call open_all(to, merged)
    end subroutine merge_into

    subroutine check_answers(name, pages, s, index, first, tasks)
        character(len=*), intent(in) :: name
        type(made_t), intent(in) :: pages(:)
        type(layered_t), intent(inout) :: s
        type(index_t), intent(in) :: index(:)
        integer, intent(in) :: first(:), tasks
        real, parameter :: SHARE(4) = [0.0, 1.0, 0.5, 0.95]
        type(task_t) :: task
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        real(real64), allocatable :: score(:)
        integer :: k, j, most_rounds
        integer(int64) :: eager
        logical :: right, ok
        allocate (question)
        ok = .true.
        most_rounds = 0
        do k = 1, factor * tasks
            call make_task(task)
            call question_parse(task%text, question)
            call right_answer(pages, task, score)
            do j = 1, size(SHARE)
                call s%keep(SHARE(j))
                eager = merge(0_int64, 1000000_int64, j <= 2)
                call search(index, question, s, answer, status, hits=HITS, eager_bytes=eager)
                right = status%ok()
                if (right) call compare(pages, answer, score, first, right)
                if (eager > 0 .and. task%phrase_n == 0) most_rounds = max(most_rounds, s%calls)
                if (SHARE(j) >= 1.0) right = right .and. s%rounds == 0
                if (.not. right .and. ok) print '(5a, f5.2)', name, ', wrong: ', task%text, ' ', ' local share', SHARE(j)
                ok = ok .and. right
            end do
        end do
        call test_assert(suite, ok, 'answers from '//name)
        call test_assert(suite, most_rounds == 2 .or. most_rounds == 3, 'at most three rounds for '//name)
    end subroutine check_answers

    subroutine compare(pages, answer, score, first, right)
        !! The hits have the largest scores, by falling score, each once.
        type(made_t), intent(in) :: pages(:)
        type(answer_t), intent(in) :: answer
        real(real64), intent(in) :: score(:)
        integer, intent(in) :: first(:)
        logical, intent(out) :: right
        real(real64), parameter :: TOLERANCE = 1.0e-4_real64      ! 10 words, each rounded to 1e-6 and with real32
        logical :: is_free(size(score))
        integer :: k, p
        right = size(answer%hits) == min(HITS, count(score > 0))
        if (.not. right) return
        is_free = .true.
        do k = 1, size(answer%hits)
            associate (hit => answer%hits(k))
                p = first(hit%file) + hit%page
                right = right .and. is_free(p) .and. abs(hit%score - score(p)) < TOLERANCE
                right = right .and. abs(hit%score - maxval(score, mask=is_free)) < TOLERANCE
                right = right .and. hit%address == pages(p)%page%address .and. hit%title == pages(p)%page%title
                is_free(p) = .false.
            end associate
        end do
    end subroutine compare

end module checked_files
