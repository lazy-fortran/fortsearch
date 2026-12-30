module fortsearch_storage
    !! Where index files lie. The caller supplies a reader for his store and a
    !! sink for new files. Those for files of the system are here.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_IO, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_open, file_close, file_read_into, file_write_from, file_info, file_info_t, &
        OPEN_READ, OPEN_WRITE, CREATE_OR_EMPTY
    implicit none
    private

    integer, parameter, public :: NAME_MAX = 64        ! room for a hash in hexadecimal digits

    type, public :: range_t
        character(len=NAME_MAX) :: file = ''
        integer(int64) :: first = 0                    ! bytes in front of it in the file
        integer(int64) :: length = 0
        integer(int64) :: place = 0                    ! bytes in front of it in the answer
    end type range_t

    type, abstract, public :: block_reader_t
    contains
        procedure(read_ranges), deferred :: read
    end type block_reader_t

    type, abstract, public :: byte_sink_t
        !! Takes a new file from its first to its last byte.
    contains
        procedure(put_bytes), deferred :: put
    end type byte_sink_t

    abstract interface
        subroutine read_ranges(self, ranges, bytes, status)
            !! All ranges of one round, which are best asked for at once.
            import :: block_reader_t, range_t, status_t, int8
            class(block_reader_t), intent(inout) :: self
            type(range_t), intent(in) :: ranges(:)
            integer(int8), intent(inout), contiguous, target :: bytes(:)
            type(status_t), intent(out) :: status
        end subroutine read_ranges

        subroutine put_bytes(self, bytes, status)
            import :: byte_sink_t, status_t, int8
            class(byte_sink_t), intent(inout) :: self
            integer(int8), intent(in), contiguous, target :: bytes(:)
            type(status_t), intent(out) :: status
        end subroutine put_bytes
    end interface

    type :: named_file_t
        character(len=NAME_MAX) :: name = ''
        type(file_t) :: file
        integer(int64) :: size = 0
    end type named_file_t

    type, extends(block_reader_t), public :: file_reader_t
        type(named_file_t), allocatable, private :: files(:)
    contains
        procedure :: add => reader_add
        procedure :: size_of => reader_size_of
        procedure :: close => reader_close
        procedure :: read => reader_read
    end type file_reader_t

    type, extends(byte_sink_t), public :: file_sink_t
        type(file_t), private :: file
        integer(int64) :: written = 0
    contains
        procedure :: open => sink_open
        procedure :: put => sink_put
        procedure :: close => sink_close
    end type file_sink_t

contains

    subroutine reader_add(self, name, path, status)
        !! Ranges name the file `path` by `name`.
        class(file_reader_t), intent(inout) :: self
        character(len=*), intent(in) :: name, path
        type(status_t), intent(out) :: status
        type(named_file_t) :: new
        type(file_info_t) :: info
        new%name = name
        call file_open(new%file, path, OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(new%file, info, status)
        if (.not. status%ok()) return
        new%size = info%size
        if (.not. allocated(self%files)) allocate (self%files(0))
        self%files = [self%files, new]
    end subroutine reader_add

    pure integer(int64) function reader_size_of(self, name) result(bytes)
        !! 0 if there is no such file.
        class(file_reader_t), intent(in) :: self
        character(len=*), intent(in) :: name
        integer :: k
        bytes = 0
        k = place_of(self, name)
        if (k > 0) bytes = self%files(k)%size
    end function reader_size_of

    pure integer function place_of(self, name) result(place)
        class(file_reader_t), intent(in) :: self
        character(len=*), intent(in) :: name
        integer :: k
        place = 0
        if (.not. allocated(self%files)) return
        do k = 1, size(self%files)
            if (self%files(k)%name == name) place = k
        end do
    end function place_of

    subroutine reader_read(self, ranges, bytes, status)
        class(file_reader_t), intent(inout) :: self
        type(range_t), intent(in) :: ranges(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        integer(int64) :: got
        integer :: k, f
        do k = 1, size(ranges)
            if (ranges(k)%length == 0) cycle
            f = place_of(self, ranges(k)%file)
            if (f == 0) then
                status = status_fail(STD_ERR_NOT_FOUND, 'no index file '//trim(ranges(k)%file))
                return
            end if
            call file_read_into(self%files(f)%file, ranges(k)%first, c_loc(bytes(ranges(k)%place + 1)), ranges(k)%length, &
                got, status)
            if (status%ok() .and. got < ranges(k)%length) status = status_fail(STD_ERR_IO, 'index file ends early')
            if (.not. status%ok()) return
        end do
    end subroutine reader_read

    subroutine reader_close(self)
        class(file_reader_t), intent(inout) :: self
        type(status_t) :: status
        integer :: k
        if (.not. allocated(self%files)) return
        do k = 1, size(self%files)
            call file_close(self%files(k)%file, status)
        end do
        deallocate (self%files)
    end subroutine reader_close

    subroutine sink_open(self, path, status)
        class(file_sink_t), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(status_t), intent(out) :: status
        self%written = 0
        call file_open(self%file, path, OPEN_WRITE, status, creation=CREATE_OR_EMPTY)
    end subroutine sink_open

    subroutine sink_put(self, bytes, status)
        class(file_sink_t), intent(inout) :: self
        integer(int8), intent(in), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        if (size(bytes) == 0) return
        call file_write_from(self%file, self%written, c_loc(bytes), size(bytes, kind=int64), status)
        self%written = self%written + size(bytes, kind=int64)
    end subroutine sink_put

    subroutine sink_close(self, status)
        class(file_sink_t), intent(inout) :: self
        type(status_t), intent(out) :: status
        call file_close(self%file, status)
    end subroutine sink_close

end module fortsearch_storage
