program test_damaged
    !! Index files with changed bytes give a status or another answer, never a
    !! read outside of an array, which the checks of the compiler would find.
    use iso_fortran_env, only: int8
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use damaged_files
    use layered_store
    use made_pages
    implicit none
    type(test_suite_t) :: suite
    type(layered_t), allocatable, target :: s
    type(index_t) :: file(1)
    type(question_t), allocatable :: question
    type(answer_t) :: answer
    type(status_t) :: status
    type(task_t) :: task
    integer :: damaged = 150, opened = 0, round, k

    call test_suite_init(suite, 'damaged')
    allocate (s, question)
    call damaged_begin(s, damaged, status)
    call index_open(file(1), s, '1', s%file(1)%n, status)
    call test_assert(suite, status%ok(), 'the file is good before')
    call index_close(file(1))
    s%file(1)%bytes(s%file(1)%n) = iachar('1', int8)
    call index_open(file(1), s, '1', s%file(1)%n, status)
    call test_assert(suite, index(status%message, 'built again') > 0, 'a file of version 1 is refused')
    do round = 1, damaged
        call damaged_open(s, file(1), status)
        if (.not. status%ok()) cycle
        opened = opened + 1
        do k = 1, 5
            call make_task(task)
            call question_parse(task%text, question)
            call search(file, question, s, answer, status)
        end do
        call index_close(file(1))
    end do
    call test_assert(suite, opened > 0 .and. opened < damaged, 'some faults are found when a file is opened')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_damaged
