program test_damaged_merge
    !! Merging a file with changed bytes gives a status or another file, never
    !! a read outside of an array, which the checks of the compiler would find.
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use damaged_files
    use layered_store
    implicit none
    type(test_suite_t) :: suite
    type(layered_t), allocatable, target :: s, merged
    type(index_t) :: file(1)
    type(status_t) :: status
    integer :: damaged = 150, refused = 0, made = 0, round

    call test_suite_init(suite, 'damaged merge')
    allocate (s)
    call damaged_begin(s, damaged, status)
    do round = 1, damaged
        call damaged_open(s, file(1), status)
        if (.not. status%ok()) cycle
        allocate (merged)
        allocate (merged%file(1))
        call merge_indexes(file, s, merged%file(1), status)
        if (status%ok()) made = made + 1
        if (.not. status%ok()) refused = refused + 1
        deallocate (merged)
        call index_close(file(1))
    end do
    print '(2(a, i0))', 'merged ', made, ', refused ', refused
    call test_assert(suite, refused > 0, 'some faults are found when a file is merged')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_damaged_merge
