module cache_readers
    !! Threads that read ranges of made files through one cache.
    use iso_c_binding, only: c_ptr, c_f_pointer
    use iso_fortran_env, only: int8, int64
    use fortsearch
    use fortstd_status, only: status_t
    use layered_store
    use made_pages, only: random_below
    implicit none
    private
    public :: read_often, read_some

    integer, parameter, public :: FILES = 3, THREADS = 4, FILE_BYTES(FILES) = [700001, 4096, 300000]
    integer, parameter, public :: ROUNDS = 3000                ! of each thread

    type, public :: work_t
        type(layered_t) :: store
        type(cached_reader_t) :: reader
        logical :: is_right = .true.
    end type work_t

contains

    subroutine read_often(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(work_t), pointer :: w(:)
        integer :: k
        call c_f_pointer(context, w, [THREADS])
        if (thread < 1) return
        do k = 1, ROUNDS
            call read_some(w(item), merge(20000, 3000, mod(k, 8) == 0), w(item)%is_right)
        end do
    end subroutine read_often

    subroutine read_some(w, longest, is_right)
        !! Up to five ranges with bytes between them that nobody asked for.
        type(work_t), intent(inout) :: w
        integer, intent(in) :: longest
        logical, intent(inout) :: is_right
        type(range_t), allocatable :: ranges(:)
        integer(int8), allocatable, target :: bytes(:)
        type(status_t) :: result
        integer(int64) :: place
        integer :: k, f
        k = 1 + random_below(5)
        allocate (ranges(k))
        place = 0
        do k = 1, size(ranges)
            f = 1 + random_below(FILES)
            ranges(k)%file = achar(48 + f)
            ranges(k)%length = 1 + random_below(min(longest, FILE_BYTES(f)))
            ranges(k)%first = random_below(FILE_BYTES(f) - int(ranges(k)%length) + 1)
            if (random_below(3) == 0) ranges(k)%first = FILE_BYTES(f) - ranges(k)%length
            ranges(k)%place = place + random_below(3)
            place = ranges(k)%place + ranges(k)%length
        end do
        allocate (bytes(place))
        call w%reader%read(ranges, bytes, result)
        is_right = is_right .and. result%ok()
        do k = 1, size(ranges)
            associate (r => ranges(k), file => w%store%file(iachar(ranges(k)%file(1:1)) - 48))
                is_right = is_right .and. all(bytes(r%place + 1:r%place + r%length) == file%bytes(r%first + 1:r%first + r%length))
            end associate
        end do
    end subroutine read_some

end module cache_readers
