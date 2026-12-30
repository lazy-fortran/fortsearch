program test_cache
    !! Bytes that come through the cache are those of the files, whatever
    !! went out or came in meanwhile, also with many threads.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int8, int64
    use cache_readers
    use fortsearch
    use fortstd_parallel, only: parallel_do
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_open, file_close, file_resize, file_remove, file_exists, OPEN_READ_WRITE
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use layered_store
    use made_pages, only: random_below
    implicit none
    character(len=*), parameter :: PATH = 'test_cache.blocks', TABLE = PATH//'.table'
    type(test_suite_t) :: suite
    type(cache_t), target :: cache
    type(work_t), target :: work(THREADS)
    type(status_t) :: status

    call test_suite_init(suite, 'cache')
    call random_init(.true., .false.)
    call remove_files()
    call make_store()
    call open_cache(24000)
    call check_threads('few blocks')
    call cache_close(cache, status)
    call open_cache(400000)
    call check_threads('two fifths of the files')
    call check_pins()
    call check_later()
    call check_other_file()
    call check_bad_table()
    call cache_close(cache, status)
    call remove_files()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine remove_files()
        type(status_t) :: ignored
        if (file_exists(PATH)) call file_remove(PATH, ignored)
        if (file_exists(TABLE)) call file_remove(TABLE, ignored)
    end subroutine remove_files

    subroutine make_store()
        integer :: f, k, t
        type(layered_t) :: s
        allocate (s%file(FILES))
        do f = 1, FILES
            s%file(f)%bytes = [(int(random_below(256) - 128, int8), k=1, FILE_BYTES(f))]
            s%file(f)%n = FILE_BYTES(f)
        end do
        do t = 1, THREADS
            work(t)%store = s
            call work(t)%store%keep(0.0)
            work(t)%reader%cache => cache
            work(t)%reader%distant => work(t)%store
        end do
    end subroutine make_store

    subroutine open_cache(most_bytes)
        integer, intent(in) :: most_bytes
        integer :: f
        call cache_open(cache, PATH, int(most_bytes, int64), status)
        call test_assert(suite, status%ok(), 'opening')
        do f = 1, FILES
            call cache_add(cache, achar(48 + f), int(FILE_BYTES(f), int64))
        end do
    end subroutine open_cache

    subroutine check_threads(room)
        !! With room for few blocks others take them while they are read.
        character(len=*), intent(in) :: room
        integer :: t, k
        call parallel_do(read_often, int(THREADS, int64), THREADS, c_loc(work))
        call test_assert(suite, all(work%is_right), 'the right bytes for all threads with room for '//room)
        call test_assert(suite, sum(work%reader%distant_rounds) == sum(work%store%rounds), 'one call for a round')
        t = sum(work%reader%distant_rounds)
        do k = 1, THREADS
            work(k)%reader%distant_rounds = 0
            work(k)%store%rounds = 0
        end do
        call test_assert(suite, t > 0 .and. t < ROUNDS * THREADS, 'some rounds need no call')
    end subroutine check_threads

    integer function calls_for(range) result(calls)
        type(range_t), intent(in) :: range
        integer(int8), allocatable, target :: bytes(:)
        allocate (bytes(range%length))
        calls = work(1)%store%calls
        call work(1)%reader%read([range], bytes, status)
        calls = work(1)%store%calls - calls
        associate (file => work(1)%store%file(iachar(range%file(1:1)) - 48))
            call test_assert(suite, status%ok() .and. all(bytes == file%bytes(range%first + 1:range%first + range%length)), &
                'the bytes of the range')
        end associate
    end function calls_for

    subroutine check_pins()
        type(range_t) :: pinned
        integer(int8), target :: bytes(97)
        logical :: is_right
        integer :: k
        pinned = range_t('1', 50000, 200000, 0)
        call cache_pin(work(1)%reader, pinned, status)
        call test_assert(suite, status%ok(), 'pinning')
        call cache_pin(work(1)%reader, range_t('1', 300000, 200000, 0), status)
        call test_assert(suite, .not. status%ok(), 'no room for more pins')
        is_right = .true.
        do k = 1, 300
            call read_some(work(1), 20000, is_right)
        end do
        call test_assert(suite, is_right .and. calls_for(pinned) == 0, 'pinned bytes stay')
        call work(1)%reader%read([range_t('4', 0, 1, 0)], bytes, status)
        call test_assert(suite, .not. status%ok(), 'an unknown file')
        call work(1)%reader%read([range_t('2', 4000, 97, 0)], bytes, status)
        call test_assert(suite, .not. status%ok(), 'behind the end of a file')
    end subroutine check_pins

    subroutine check_later()
        !! After closing all is there, after a crash nothing, and never wrong bytes.
        type(range_t), parameter :: PINNED = range_t('1', 50000, 200000, 0), OTHER = range_t('3', 1000, 5000, 0)
        type(file_t) :: file
        logical :: is_right
        integer :: k
        k = calls_for(OTHER)
        call cache_close(cache, status)
        call test_assert(suite, status%ok(), 'closing')
        call open_cache(400000)
        call test_assert(suite, calls_for(PINNED) == 0 .and. calls_for(OTHER) == 0, 'all is there after closing')
        is_right = .true.
        do k = 1, 300
            call read_some(work(1), 20000, is_right)
        end do
        call test_assert(suite, is_right .and. calls_for(PINNED) == 0, 'pinned bytes stay after closing')
        call test_assert(suite, .not. file_exists(TABLE), 'no table while the cache is open')
        call file_open(file, PATH, OPEN_READ_WRITE, status)
        call file_resize(file, 10000_int64, status)
        call file_close(file, status)
        call test_assert(suite, calls_for(PINNED) > 0, 'bytes that the disk lost come again')
        call cache_close(cache, status)
        call remove_files()
        call open_cache(400000)
    end subroutine check_later

    subroutine check_other_file()
        !! A name that comes again with other bytes.
        integer :: k
        k = calls_for(range_t('3', 0, 5000, 0))
        call cache_remove(cache, '3')
        work(1)%store%file(3)%bytes = -1_int8 - work(1)%store%file(3)%bytes
        call cache_add(cache, '3', int(FILE_BYTES(3), int64))
        call test_assert(suite, calls_for(range_t('3', 0, 5000, 0)) == 1, 'nothing of the old file')
    end subroutine check_other_file

    subroutine check_bad_table()
        !! It is not used.
        integer :: unit, round, k, n
        logical :: is_right
        is_right = .true.
        do round = 1, 30
            do k = 1, 20
                call read_some(work(1), 9000, is_right)
            end do
            call cache_close(cache, status)
            open (newunit=unit, file=TABLE, access='stream', form='unformatted')
            inquire (unit=unit, size=n)
            do k = 1, 3
                write (unit, pos=1 + random_below(n)) achar(random_below(256))
            end do
            close (unit)
            call open_cache(400000)
        end do
        call test_assert(suite, is_right, 'the right bytes after a damaged table')
        call test_assert(suite, calls_for(range_t('1', 50000, 200000, 0)) > 0, 'nothing is there after a damaged table')
    end subroutine check_bad_table

end program test_cache
