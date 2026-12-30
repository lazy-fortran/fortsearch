module fortsearch_hot
    !! What of an index file is worth a place on a fast disk before the first
    !! question comes.
    use iso_fortran_env, only: int64
    use fortsearch_index, only: index_t, index_frame
    use fortsearch_storage, only: range_t
    implicit none
    private
    public :: hot_ranges

contains

    subroutine hot_ranges(index, ranges)
        !! The local part, which `index_open` reads, and the addresses of the
        !! pages if the file has no texts: every answer needs some of them,
        !! and they save it a round.
        type(index_t), intent(in) :: index
        type(range_t), allocatable, intent(out) :: ranges(:)
        integer(int64), parameter :: FEW_BYTES = 100       ! of a page without texts
        integer(int64) :: place, length, first, behind
        logical :: ok
        ranges = [range_t(index%name, index%blocks_bytes, size(index%top, kind=int64), 0)]
        if (index%pages == 0) return
        call index_frame(index, index%pages - 1, place, length, first, behind, ok)
        if (ok .and. place + length <= FEW_BYTES * index%pages) ranges = [ranges, range_t(index%name, 0, place + length, 0)]
    end subroutine hot_ranges

end module fortsearch_hot
