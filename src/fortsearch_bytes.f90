module fortsearch_bytes
    !! Bytes that grow, and numbers in them. A number of variable length has 7
    !! bits in each byte, the lowest first, and 128 in all bytes but the last.
    use iso_fortran_env, only: int8, int32, int64
    implicit none
    private
    public :: add_byte, add_bytes, add_text, add_number, add_long, reserve
    public :: read_number, long_at, put_text, take_text, text_equal, text_before

    type, public :: bytes_t
        integer(int8), allocatable :: b(:)
        integer(int64) :: n = 0
    end type bytes_t

contains

    subroutine reserve(a, more)
        !! Room for `more` bytes behind the present ones.
        type(bytes_t), intent(inout) :: a
        integer(int64), intent(in) :: more
        integer(int8), allocatable :: grown(:)
        if (.not. allocated(a%b)) allocate (a%b(max(64_int64, more)))
        if (a%n + more <= size(a%b, kind=int64)) return
        allocate (grown(max(a%n + more, 2 * size(a%b, kind=int64))))
        grown(1:a%n) = a%b(1:a%n)
        call move_alloc(grown, a%b)
    end subroutine reserve

    subroutine add_byte(a, value)
        type(bytes_t), intent(inout) :: a
        integer, intent(in) :: value            ! 0 to 255
        call reserve(a, 1_int64)
        a%n = a%n + 1
        a%b(a%n) = byte(value)
    end subroutine add_byte

    subroutine add_bytes(a, bytes)
        type(bytes_t), intent(inout) :: a
        integer(int8), intent(in), contiguous :: bytes(:)
        call reserve(a, size(bytes, kind=int64))
        a%b(a%n + 1:a%n + size(bytes)) = bytes
        a%n = a%n + size(bytes)
    end subroutine add_bytes

    subroutine add_text(a, text)
        type(bytes_t), intent(inout) :: a
        character(len=*), intent(in) :: text
        call reserve(a, len(text, kind=int64))
        call put_text(a%b, a%n, text)
        a%n = a%n + len(text)
    end subroutine add_text

    pure subroutine put_text(b, place, text)
        !! `text` behind the first `place` bytes.
        integer(int8), intent(inout), contiguous :: b(:)
        integer(int64), intent(in) :: place
        character(len=*), intent(in) :: text
        integer :: k
        do k = 1, len(text)
            b(place + k) = byte(ichar(text(k:k)))
        end do
    end subroutine put_text

    subroutine add_number(a, value)
        type(bytes_t), intent(inout) :: a
        integer(int64), intent(in) :: value     ! not negative
        integer(int64) :: rest
        call reserve(a, 9_int64)
        rest = value
        do while (rest >= 128)
            a%n = a%n + 1
            a%b(a%n) = byte(ior(int(iand(rest, 127_int64)), 128))
            rest = shiftr(rest, 7)
        end do
        a%n = a%n + 1
        a%b(a%n) = int(rest, int8)
    end subroutine add_number

    subroutine add_long(a, value)
        !! As 8 bytes, the lowest first.
        type(bytes_t), intent(inout) :: a
        integer(int64), intent(in) :: value
        integer(int64) :: rest
        integer :: k
        call reserve(a, 8_int64)
        rest = value
        do k = 1, 8
            a%b(a%n + k) = byte(int(iand(rest, 255_int64)))
            rest = shiftr(rest, 8)
        end do
        a%n = a%n + 8
    end subroutine add_long

    pure subroutine read_number(b, place, value)
        !! The number behind the first `place` bytes, which grows by its length.
        !! At the end of the bytes or for a number that is too long the value is -1.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place
        integer(int64), intent(out) :: value
        integer :: shift
        integer(int64) :: part
        value = 0
        do shift = 0, 56, 7
            if (place >= size(b, kind=int64) .or. place < 0) exit
            place = place + 1
            part = b(place)
            value = ior(value, shiftl(iand(part, 127_int64), shift))
            if (part >= 0) return
        end do
        value = -1
    end subroutine read_number

    pure integer(int64) function long_at(b, place) result(value)
        !! The 8 bytes behind the first `place` ones, 0 outside.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: place
        integer :: k
        value = 0
        if (place < 0 .or. place + 8 > size(b, kind=int64)) return
        do k = 8, 1, -1
            value = ior(shiftl(value, 8), iand(int(b(place + k), int64), 255_int64))
        end do
    end function long_at

    pure logical function text_equal(b, place, text)
        !! Whether `text` stands behind the first `place` bytes.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: place
        character(len=*), intent(in) :: text
        integer :: k
        text_equal = .false.
        if (place < 0 .or. place + len(text) > size(b, kind=int64)) return
        do k = 1, len(text)
            if (b(place + k) /= byte(ichar(text(k:k)))) return
        end do
        text_equal = .true.
    end function text_equal

    elemental integer(int8) function byte(value)
        integer, intent(in) :: value
        byte = int(merge(value, value - 256, value < 128), int8)
    end function byte

    pure subroutine take_text(bytes, piece, text)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: piece(2)
        character(len=:), allocatable, intent(out) :: text
        integer(int64) :: k
        allocate (character(len=piece(2) - piece(1)) :: text)
        do k = 1, piece(2) - piece(1)
            text(k:k) = char(iand(int(bytes(piece(1) + k)), 255))
        end do
    end subroutine take_text

    pure logical function text_before(a, b)
        !! By the bytes, and a text before all longer ones that begin with it.
        !! Fortran would add spaces to the shorter one.
        character(len=*), intent(in) :: a, b
        integer :: k
        do k = 1, min(len(a), len(b))
            if (a(k:k) == b(k:k)) cycle
            text_before = ichar(a(k:k)) < ichar(b(k:k))
            return
        end do
        text_before = len(a) < len(b)
    end function text_before

end module fortsearch_bytes
