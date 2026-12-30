module page_files
    !! Pages in a text file, one in each line, with tabs between
    !! address, title, headings, language, seconds since 1970 and text.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int64
    use fortsearch, only: page_t
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_open, file_close, file_read_into, OPEN_READ
    implicit none
    private
    public :: pages_open, pages_next, pages_close

    integer(int64), parameter :: PART = 4194304

    type, public :: page_file_t
        type(file_t), private :: file
        character(len=:), pointer, private :: buffer => null()
        integer(int64), private :: next = 1, filled = 0, place = 0
        logical, private :: is_at_end = .false.
    end type page_file_t

contains

    subroutine pages_open(f, name, status)
        type(page_file_t), intent(out) :: f
        character(len=*), intent(in) :: name
        type(status_t), intent(out) :: status
        call file_open(f%file, name, OPEN_READ, status)
        allocate (character(len=2 * PART) :: f%buffer)
    end subroutine pages_open

    subroutine pages_close(f)
        type(page_file_t), intent(inout) :: f
        type(status_t) :: status
        call file_close(f%file, status)
        if (associated(f%buffer)) deallocate (f%buffer)
    end subroutine pages_close

    subroutine pages_next(f, page, found)
        type(page_file_t), intent(inout) :: f
        type(page_t), intent(inout) :: page
        logical, intent(out) :: found
        character(len=20) :: digits
        integer(int64) :: last, begin
        integer :: k, status
        call find_line(f, last)
        found = last >= f%next
        if (.not. found) return
        associate (line => f%buffer(f%next:last))
            begin = 1
            do k = 1, 5
                select case (k)
                case (1)
                    page%address = field()
                case (2)
                    page%title = field()
                case (3)
                    page%headings = field()
                case (4)
                    page%language = field()
                case (5)
                    digits = field()
                    read (digits, *, iostat=status) page%time
                    if (status /= 0) page%time = 0
                end select
            end do
            page%text = line(begin:)
            page%identity = ''
        end associate
        f%next = last + 2

    contains

        function field() result(text)
            character(len=:), allocatable :: text
            integer(int64) :: n
            associate (line => f%buffer(f%next:last))
                n = index(line(begin:), achar(9), kind=int64)
                if (n == 0) n = len(line, kind=int64) - begin + 2
                text = line(begin:begin + n - 2)
                begin = min(begin + n, len(line, kind=int64) + 1)
            end associate
        end function field

    end subroutine pages_next

    subroutine find_line(f, last)
        !! The line at `next` ends at `last`. Reads on if it is not complete.
        type(page_file_t), intent(inout) :: f
        integer(int64), intent(out) :: last
        character(len=:), pointer :: larger
        integer(int64) :: n, got
        type(status_t) :: status
        do
            n = index(f%buffer(f%next:f%filled), achar(10), kind=int64)
            last = f%next + n - 2
            if (n > 0) return
            last = f%filled
            if (f%is_at_end) return
            if (f%next > 1) then
                f%buffer(:f%filled - f%next + 1) = f%buffer(f%next:f%filled)
                f%filled = f%filled - f%next + 1
                f%next = 1
            end if
            if (f%filled + PART > len(f%buffer, kind=int64)) then
                allocate (character(len=2 * len(f%buffer, kind=int64)) :: larger)
                larger(:f%filled) = f%buffer(:f%filled)
                deallocate (f%buffer)
                f%buffer => larger
            end if
            call file_read_into(f%file, f%place, c_loc(f%buffer(f%filled + 1:f%filled + 1)), PART, got, status)
            f%place = f%place + got
            f%filled = f%filled + got
            f%is_at_end = got < PART
        end do
    end subroutine find_line

end module page_files
