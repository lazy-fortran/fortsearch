module layered_store
    !! Index files in memory of which some parts are local and the others take
    !! a journey. A round is a call that needs at least one distant part.
    use iso_fortran_env, only: int8, int64
    use fortsearch, only: block_reader_t, byte_sink_t, range_t
    use fortstd_status, only: status_t, status_fail, STD_ERR_NOT_FOUND
    use fortstd_system, only: time_sleep
    implicit none
    private

    integer(int64), parameter, public :: PART = 512

    type, extends(byte_sink_t), public :: memory_file_t
        integer(int8), allocatable :: bytes(:)
        integer(int64) :: n = 0
    contains
        procedure :: put => memory_put
    end type memory_file_t

    type, extends(block_reader_t), public :: layered_t
        type(memory_file_t), allocatable :: file(:)           ! named 1, 2, ...
        logical, allocatable :: is_local(:, :)                ! by part and file
        integer(int64) :: delay = 0                           ! nanoseconds
        integer :: calls = 0, rounds = 0
        integer(int64) :: distant_bytes = 0
    contains
        procedure :: read => layered_read
        procedure :: keep => layered_keep
    end type layered_t

contains

    subroutine memory_put(self, bytes, status)
        class(memory_file_t), intent(inout) :: self
        integer(int8), intent(in), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        integer(int8), allocatable :: grown(:)
        status = status_t()
        if (.not. allocated(self%bytes)) allocate (self%bytes(65536))
        if (self%n + size(bytes) > size(self%bytes)) then
            allocate (grown(2 * (self%n + size(bytes))))
            grown(:self%n) = self%bytes(:self%n)
            call move_alloc(grown, self%bytes)
        end if
        self%bytes(self%n + 1:self%n + size(bytes)) = bytes
        self%n = self%n + size(bytes)
    end subroutine memory_put

    subroutine layered_keep(self, share)
        !! This share of all parts is local from now on.
        class(layered_t), intent(inout) :: self
        real, intent(in) :: share
        real, allocatable :: x(:, :)
        if (allocated(self%is_local)) deallocate (self%is_local)
        allocate (x(0:maxval(self%file%n) / PART, size(self%file)))
        allocate (self%is_local(0:maxval(self%file%n) / PART, size(self%file)))
        call random_number(x)
        self%is_local = x < share
        self%calls = 0
        self%rounds = 0
        self%distant_bytes = 0
    end subroutine layered_keep

    subroutine layered_read(self, ranges, bytes, status)
        class(layered_t), intent(inout) :: self
        type(range_t), intent(in) :: ranges(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        integer(int64) :: before, p
        integer :: k, f, io
        status = status_t()
        before = self%distant_bytes
        do k = 1, size(ranges)
            read (ranges(k)%file, *, iostat=io) f
            if (io /= 0 .or. f < 1 .or. f > size(self%file) .or. ranges(k)%first < 0) then
                status = status_fail(STD_ERR_NOT_FOUND, 'no such file')
                return
            end if
            associate (file => self%file(f), r => ranges(k))
                if (r%first + r%length > file%n) then
                    status = status_fail(STD_ERR_NOT_FOUND, 'behind the end')
                    return
                end if
                bytes(r%place + 1:r%place + r%length) = file%bytes(r%first + 1:r%first + r%length)
                if (.not. allocated(self%is_local)) cycle
                do p = r%first / PART, (r%first + r%length - 1) / PART
                    if (.not. self%is_local(p, f)) self%distant_bytes = self%distant_bytes + PART
                end do
            end associate
        end do
        self%calls = self%calls + 1
        if (self%distant_bytes == before) return
        self%rounds = self%rounds + 1
        if (self%delay > 0) call time_sleep(self%delay)
    end subroutine layered_read

end module layered_store
