program test_damaged_phrases
    !! As test_damaged, with a phrase in each question, so that filters and
    !! texts of many pages are read.
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use damaged_files
    use layered_store
    implicit none
    type(test_suite_t) :: suite
    type(layered_t), allocatable, target :: s
    type(index_t) :: file(1)
    type(status_t) :: status
    integer :: damaged = 150, opened = 0, round

    call test_suite_init(suite, 'damaged phrases')
    allocate (s)
    call damaged_begin(s, damaged, status)
    do round = 1, damaged
        call damaged_open(s, file(1), status)
        if (.not. status%ok()) cycle
        opened = opened + 1
        call damaged_ask(s, file, with_phrase=.true., questions=1)
        call index_close(file(1))
    end do
    call test_assert(suite, opened > damaged / 2, 'most files can be opened')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_damaged_phrases
