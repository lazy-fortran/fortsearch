program test_damaged
    !! Index files with changed bytes give a status or another answer, never a
    !! read outside of an array, which the checks of the compiler would find.
    !! With an argument: other random numbers, and that many files.
    use iso_fortran_env, only: int8, int64
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use layered_store
    use made_pages
    implicit none
    type(test_suite_t) :: suite
    integer :: damaged = 150
    character(len=20) :: argument

    call test_suite_init(suite, 'damaged')
    call random_init(command_argument_count() == 0, .false.)
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        read (argument, *) damaged
    end if
    call check_damaged_files()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check_damaged_files()
        type(layered_t), allocatable, target :: s, target_store
        type(builder_t), allocatable :: builder
        type(made_t), allocatable :: pages(:)
        type(index_t) :: index(1)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        type(task_t) :: task
        integer(int8), allocatable :: good(:)
        integer(int64) :: place, n
        integer :: round, k, opened
        opened = 0
        allocate (question, s, builder, pages(2300))
        allocate (s%file(1))
        call make_pages(pages)
        call builder_open(builder, s%file(1))
        do k = 1, size(pages)
            call builder_add(builder, pages(k)%page)
        end do
        call builder_finish(builder, status)
        n = s%file(1)%n
        good = s%file(1)%bytes(:n)
        call index_open(index(1), s, '1', n, status)
        call test_assert(suite, status%ok(), 'the file is good before')
        call index_close(index(1))
        s%file(1)%bytes(n) = iachar('1', int8)
        call index_open(index(1), s, '1', n, status)
        call test_assert(suite, index_text(status%message, 'built again') > 0, 'a file of version 1 is refused')
        do round = 1, damaged
            s%file(1)%bytes(:n) = good
            do k = 1, 1 + random_below(8)
                place = 1 + random_below(int(n))
                if (random_below(2) == 0) place = index_place(good, n)
                s%file(1)%bytes(place) = int(random_below(256) - 128, int8)
            end do
            call index_open(index(1), s, '1', n, status)
            if (status%ok()) then
                opened = opened + 1
                do k = 1, 5
                    call make_task(task)
                    call question_parse(task%text, question)
                    call search(index, question, s, answer, status)
                end do
                allocate (target_store)
                allocate (target_store%file(1))
                call merge_indexes(index, s, target_store%file(1), status)
                deallocate (target_store)
                call index_close(index(1))
            end if
        end do
        call test_assert(suite, opened > 0 .and. opened < damaged, 'some faults are found when a file is opened')
    end subroutine check_damaged_files

    pure integer function index_text(text, part)
        character(len=*), intent(in) :: text, part
        index_text = index(text, part)
    end function index_text

    integer(int64) function index_place(bytes, n)
        !! Somewhere in the local part, whose place is in the footer.
        use fortsearch_bytes, only: long_at
        integer(int8), intent(in) :: bytes(:)
        integer(int64), intent(in) :: n
        integer(int64) :: first
        first = long_at(bytes, n - FOOTER_BYTES + 8)
        index_place = first + 1 + random_below(int(n - first))
    end function index_place

end program test_damaged
