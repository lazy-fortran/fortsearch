module fortsearch_best
    !! The best pages so far. Of two with the same score the one that comes
    !! first in the files is better, so that the result never depends on the
    !! order of the work.
    use iso_fortran_env, only: int32
    implicit none
    private
    public :: best_open, best_add, best_sort, best_bar

    type, public :: found_t
        integer(int32) :: score = 0
        integer :: file = 0
        integer(int32) :: page = 0
    end type found_t

    type, public :: best_t
        integer :: n = 0
        type(found_t), allocatable :: item(:)        ! a heap with the worst one on top
    end type best_t

contains

    subroutine best_open(best, most)
        type(best_t), intent(inout) :: best
        integer, intent(in) :: most
        best%n = 0
        if (allocated(best%item)) then
            if (size(best%item) == most) return
            deallocate (best%item)
        end if
        allocate (best%item(most))
    end subroutine best_open

    pure integer(int32) function best_bar(best)
        !! Pages with a lower score cannot get in.
        type(best_t), intent(in) :: best
        best_bar = 1
        if (best%n == size(best%item)) best_bar = best%item(1)%score
    end function best_bar

    pure logical function is_worse(a, b)
        type(found_t), intent(in) :: a, b
        if (a%score /= b%score) then
            is_worse = a%score < b%score
        else if (a%file /= b%file) then
            is_worse = a%file > b%file
        else
            is_worse = a%page > b%page
        end if
    end function is_worse

    pure subroutine best_add(best, item)
        type(best_t), intent(inout) :: best
        type(found_t), intent(in) :: item
        integer :: k, up
        if (best%n < size(best%item)) then
            best%n = best%n + 1
            k = best%n
            do while (k > 1)
                up = k / 2
                if (.not. is_worse(item, best%item(up))) exit
                best%item(k) = best%item(up)
                k = up
            end do
            best%item(k) = item
        else if (is_worse(best%item(1), item)) then
            call sink(best, item, best%n)
        end if
    end subroutine best_add

    pure subroutine sink(best, item, n)
        !! Puts the item on top of the first n ones and lets it go down.
        type(best_t), intent(inout) :: best
        type(found_t), intent(in) :: item
        integer, intent(in) :: n
        integer :: k, down
        k = 1
        do
            down = 2 * k
            if (down > n) exit
            if (down < n) then
                if (is_worse(best%item(down + 1), best%item(down))) down = down + 1
            end if
            if (.not. is_worse(best%item(down), item)) exit
            best%item(k) = best%item(down)
            k = down
        end do
        best%item(k) = item
    end subroutine sink

    pure subroutine best_sort(best)
        !! The best one first. Nothing can be added afterwards.
        type(best_t), intent(inout) :: best
        type(found_t) :: last
        integer :: k
        do k = best%n, 2, -1
            last = best%item(k)
            best%item(k) = best%item(1)
            call sink(best, last, k - 1)
        end do
    end subroutine best_sort

end module fortsearch_best
