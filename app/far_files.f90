module far_files
    !! Files of this computer that answer as slowly as a bucket.
    use iso_fortran_env, only: int8, int64
    use fortsearch, only: block_reader_t, file_reader_t, range_t
    use fortstd_status, only: status_t
    use fortstd_system, only: time_sleep, time_steady
    implicit none
    private

    type, extends(block_reader_t), public :: far_reader_t
        type(file_reader_t) :: files
        integer(int64) :: delay = 0            ! nanoseconds of a call, whose ranges are asked for at the same time
    contains
        procedure :: read => far_read
    end type far_reader_t

contains

    subroutine far_read(self, ranges, bytes, status)
        class(far_reader_t), intent(inout) :: self
        type(range_t), intent(in) :: ranges(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        integer(int64) :: until
        until = time_steady() + self%delay
        call self%files%read(ranges, bytes, status)
        do while (time_steady() < until)
            call time_sleep(min(100000_int64, until - time_steady()))         ! long ones take longer than asked
        end do
    end subroutine far_read

end module far_files
