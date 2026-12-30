module fortsearch_chains
    !! Many byte sequences that grow at the same time, one for each term. Each
    !! lies in pieces of growing size.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_bytes, only: bytes_t, reserve
    implicit none
    private
    public :: chains_clear, chain_new, chain_add, chain_read, chains_memory

    integer, parameter :: UNIT = 8, FIRST_PIECE = 1, LARGEST_PIECE = 128     ! sizes in units

    type, public :: chains_t
        !! A piece begins with the number of the next one in 4 bytes and is
        !! counted in units of 8 bytes, so that 32 bits reach 16 GB.
        integer(int8), allocatable, private :: pool(:)
        integer(int64), private :: used = 0
        integer(int32), allocatable, private :: head(:), tail(:)
        integer(int32), allocatable, private :: filled(:), piece(:)           ! bytes and units of the last piece
    end type chains_t

contains

    subroutine chains_clear(c)
        type(chains_t), intent(inout) :: c
        c%used = 0
        if (.not. allocated(c%pool)) allocate (c%pool(65536), c%head(1024), c%tail(1024), c%filled(1024), c%piece(1024))
    end subroutine chains_clear

    pure integer(int64) function chains_memory(c) result(n)
        !! Bytes in use.
        type(chains_t), intent(in) :: c
        n = c%used + 16 * size(c%head, kind=int64)
    end function chains_memory

    subroutine chain_new(c, number)
        !! Numbers follow each other from 1.
        type(chains_t), intent(inout) :: c
        integer(int32), intent(in) :: number
        integer(int32) :: begin
        if (number > size(c%head)) then
            call double(c%head)
            call double(c%tail)
            call double(c%filled)
            call double(c%piece)
        end if
        c%piece(number) = FIRST_PIECE
        c%filled(number) = 4
        call new_piece(c, FIRST_PIECE, begin)
        c%head(number) = begin
        c%tail(number) = begin
    end subroutine chain_new

    subroutine double(a)
        integer(int32), allocatable, intent(inout) :: a(:)
        integer(int32), allocatable :: grown(:)
        allocate (grown(2 * size(a)))
        grown(:size(a)) = a
        grown(size(a) + 1:) = 0
        call move_alloc(grown, a)
    end subroutine double

    subroutine new_piece(c, units, begin)
        type(chains_t), intent(inout) :: c
        integer, intent(in) :: units
        integer(int32), intent(out) :: begin
        integer(int8), allocatable :: grown(:)
        begin = int(c%used / UNIT, int32)
        if (c%used + units * UNIT > size(c%pool, kind=int64)) then
            allocate (grown(2 * size(c%pool, kind=int64)))
            grown(:c%used) = c%pool(:c%used)
            call move_alloc(grown, c%pool)
        end if
        c%used = c%used + units * UNIT
    end subroutine new_piece

    subroutine chain_add(c, number, bytes)
        type(chains_t), intent(inout) :: c
        integer(int32), intent(in) :: number
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64) :: place
        integer(int32) :: next
        integer :: done, n
        done = 0
        do while (done < size(bytes))
            n = min(size(bytes) - done, c%piece(number) * UNIT - c%filled(number))
            place = int(c%tail(number), int64) * UNIT
            if (n == 0) then
                c%piece(number) = min(2 * c%piece(number), LARGEST_PIECE)
                call new_piece(c, c%piece(number), next)
                c%pool(place + 1:place + 4) = transfer(next, 0_int8, 4)
                c%tail(number) = next
                c%filled(number) = 4
                cycle
            end if
            place = place + c%filled(number)
            c%pool(place + 1:place + n) = bytes(done + 1:done + n)
            c%filled(number) = c%filled(number) + n
            done = done + n
        end do
    end subroutine chain_add

    subroutine chain_read(c, number, a)
        !! Adds the whole sequence to `a`.
        type(chains_t), intent(in) :: c
        integer(int32), intent(in) :: number
        type(bytes_t), intent(inout) :: a
        integer(int64) :: place
        integer(int32) :: piece
        integer :: units, n
        piece = c%head(number)
        units = FIRST_PIECE
        do
            place = int(piece, int64) * UNIT
            n = units * UNIT - 4
            if (piece == c%tail(number)) n = c%filled(number) - 4
            call reserve(a, int(n, int64))
            a%b(a%n + 1:a%n + n) = c%pool(place + 5:place + 4 + n)
            a%n = a%n + n
            if (piece == c%tail(number)) return
            piece = transfer(c%pool(place + 1:place + 4), piece)
            units = min(2 * units, LARGEST_PIECE)
        end do
    end subroutine chain_read

end module fortsearch_chains
