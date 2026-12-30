module fortsearch_sorting
    !! The order of texts by their bytes.
    use iso_fortran_env, only: int32, int64
    use fortsearch_hash, only: texts_t
    implicit none
    private
    public :: sort_texts

contains

    subroutine sort_texts(t, order)
        !! `order(k)` is the number of the k-th text.
        type(texts_t), intent(in) :: t
        integer(int32), allocatable, intent(out) :: order(:)
        integer(int64), allocatable :: start(:)
        integer(int32) :: k
        allocate (order(t%count), start(t%count))
        do k = 1, t%count
            order(k) = k
            start(k) = seven_bytes(t, k, 0)
        end do
        call sort_part(t, order, start, 1, int(t%count), 0)
    end subroutine sort_texts

    pure integer(int64) function seven_bytes(t, number, depth) result(value)
        !! The bytes behind the first `depth` ones, 0 behind the end, as a
        !! number with the same order.
        type(texts_t), intent(in) :: t
        integer(int32), intent(in) :: number
        integer, intent(in) :: depth
        integer(int64) :: k, last
        integer :: j
        value = 0
        last = t%begin(number + 1) - 1
        do j = 1, 7
            k = t%begin(number) + depth + j - 1
            value = shiftl(value, 9)
            if (k <= last) value = value + ichar(t%bytes(k:k)) + 1
        end do
    end function seven_bytes

    recursive subroutine sort_part(t, order, start, first, last, depth)
        !! Quicksort by 7 bytes at a time. The part with equal ones goes on
        !! with the next 7.
        type(texts_t), intent(in) :: t
        integer(int32), intent(inout) :: order(:)
        integer(int64), intent(inout) :: start(:)
        integer, intent(in) :: first, last, depth
        integer(int64) :: middle
        integer :: low, high, k
        low = first
        high = last
        if (low >= high) return
        middle = median(start(low), start((low + high) / 2), start(high))
        k = low
        do while (k <= high)
            if (start(k) < middle) then
                call exchange(k, low)
                low = low + 1
                k = k + 1
            else if (start(k) > middle) then
                call exchange(k, high)
                high = high - 1
            else
                k = k + 1
            end if
        end do
        call sort_part(t, order, start, first, low - 1, depth)
        call sort_part(t, order, start, high + 1, last, depth)
        if (low == high .or. iand(middle, 511_int64) == 0) return
        do k = low, high
            start(k) = seven_bytes(t, order(k), depth + 7)
        end do
        call sort_part(t, order, start, low, high, depth + 7)

    contains

        subroutine exchange(a, b)
            integer, intent(in) :: a, b
            integer(int32) :: number
            integer(int64) :: value
            number = order(a)
            order(a) = order(b)
            order(b) = number
            value = start(a)
            start(a) = start(b)
            start(b) = value
        end subroutine exchange

    end subroutine sort_part

    pure integer(int64) function median(a, b, c)
        integer(int64), intent(in) :: a, b, c
        median = max(min(a, b), min(max(a, b), c))
    end function median

end module fortsearch_sorting
