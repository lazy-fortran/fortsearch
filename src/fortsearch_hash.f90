module fortsearch_hash
    !! From texts to numbers 1, 2, ... in the order in which they come first.
    use iso_fortran_env, only: int32, int64
    implicit none
    private
    public :: number_of, text_of, texts_clear, texts_memory, hash_of, mixed

    type, public :: texts_t
        !! `begin(k)` is where text k starts, and `begin(k + 1)` lies behind it.
        character(len=:), allocatable :: bytes
        integer(int64), allocatable :: begin(:)
        integer(int32), allocatable, private :: slot(:), mark(:)      ! number of the text and more bits of its hash
        integer(int32) :: count = 0
    end type texts_t

    integer(int64), parameter, public :: LOW = 4294967295_int64
    integer(int64), parameter :: FACTOR = 2097192037_int64            ! a prime below 2**31, so that no product overflows

contains

    subroutine texts_clear(t)
        type(texts_t), intent(inout) :: t
        t%count = 0
        if (.not. allocated(t%slot)) then
            allocate (t%slot(0:1023), t%mark(0:1023), t%begin(512))
            allocate (character(len=8192) :: t%bytes)
        end if
        t%slot = 0
        t%begin(1) = 1
    end subroutine texts_clear

    pure integer(int64) function texts_memory(t) result(n)
        !! Bytes in use. The table of numbers is filled when it grows.
        type(texts_t), intent(in) :: t
        n = t%begin(t%count + 1) - 1 + 8 * int(t%count, int64) + 8 * size(t%slot, kind=int64)
    end function texts_memory

    pure integer(int64) function hash_of(text) result(h)
        character(len=*), intent(in) :: text
        integer :: k
        integer(int64) :: part
        h = len(text)
        do k = 1, len(text) - 3, 4
            part = ior(ior(ichar(text(k:k)), shiftl(ichar(text(k + 1:k + 1)), 8)), &
                ior(shiftl(ichar(text(k + 2:k + 2)), 16), shiftl(ichar(text(k + 3:k + 3)), 24)))
            h = mixed(ieor(h, part))
        end do
        do k = len(text) - mod(len(text), 4) + 1, len(text)
            h = mixed(ieor(h, int(ichar(text(k:k)), int64)))
        end do
    end function hash_of

    pure integer(int64) function mixed(x)
        integer(int64), intent(in) :: x
        mixed = iand(x, LOW) * FACTOR + shiftr(x, 32)
        mixed = ieor(mixed, shiftr(mixed, 29))
    end function mixed

    subroutine number_of(t, text, number, is_new)
        !! The number of the text, which gets the next one if it is new.
        type(texts_t), intent(inout) :: t
        character(len=*), intent(in) :: text
        integer(int32), intent(out) :: number
        logical, intent(out) :: is_new
        integer(int64) :: h, last, begin
        integer(int32) :: mark
        if (2 * (t%count + 1) > size(t%slot)) call grow(t)
        h = hash_of(text)
        mark = int(iand(shiftr(h, 32), int(huge(0_int32), int64)), int32)
        last = size(t%slot, kind=int64) - 1
        h = iand(h, last)
        is_new = .false.
        do
            number = t%slot(h)
            if (number == 0) exit
            if (t%mark(h) == mark) then
                begin = t%begin(number)
                if (t%begin(number + 1) - begin == len(text)) then
                    if (t%bytes(begin:t%begin(number + 1) - 1) == text) return
                end if
            end if
            h = iand(h + 1, last)
        end do
        is_new = .true.
        t%count = t%count + 1
        number = t%count
        t%slot(h) = number
        t%mark(h) = mark
        call append(t, text)
    end subroutine number_of

    subroutine append(t, text)
        type(texts_t), intent(inout) :: t
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: bytes
        integer(int64), allocatable :: begin(:)
        integer(int64) :: first
        first = t%begin(t%count)
        if (first + len(text) - 1 > len(t%bytes, kind=int64)) then
            allocate (character(len=2 * len(t%bytes, kind=int64) + len(text)) :: bytes)
            bytes(:first - 1) = t%bytes(:first - 1)
            call move_alloc(bytes, t%bytes)
        end if
        if (t%count + 1 > size(t%begin)) then
            allocate (begin(2 * size(t%begin)))
            begin(:t%count) = t%begin(:t%count)
            call move_alloc(begin, t%begin)
        end if
        t%bytes(first:first + len(text) - 1) = text
        t%begin(t%count + 1) = first + len(text)
    end subroutine append

    subroutine grow(t)
        type(texts_t), intent(inout) :: t
        integer(int32), allocatable :: slot(:), mark(:)
        integer(int64) :: k, h, last
        if (.not. allocated(t%slot)) then
            call texts_clear(t)
            return
        end if
        last = 2 * size(t%slot, kind=int64) - 1
        allocate (slot(0:last), mark(0:last))
        slot = 0
        do k = 0, size(t%slot, kind=int64) - 1
            if (t%slot(k) == 0) cycle
            h = iand(hash_of(t%bytes(t%begin(t%slot(k)):t%begin(t%slot(k) + 1) - 1)), last)
            do while (slot(h) /= 0)
                h = iand(h + 1, last)
            end do
            slot(h) = t%slot(k)
            mark(h) = t%mark(k)
        end do
        call move_alloc(slot, t%slot)
        call move_alloc(mark, t%mark)
    end subroutine grow

    subroutine text_of(t, number, first, last)
        !! Text `number` is t%bytes(first:last).
        type(texts_t), intent(in) :: t
        integer(int32), intent(in) :: number
        integer(int64), intent(out) :: first, last
        first = t%begin(number)
        last = t%begin(number + 1) - 1
    end subroutine text_of

end module fortsearch_hash
