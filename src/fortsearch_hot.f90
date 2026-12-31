module fortsearch_hot
    !! What of an index file is worth a place on a fast disk before the first
    !! question comes.
    use iso_fortran_env, only: int64
    use fortsearch_index, only: index_t, index_frame, index_pairs
    use fortsearch_storage, only: range_t
    implicit none
    private
    public :: hot_ranges

contains

    subroutine hot_ranges(index, ranges)
        !! The local part, which `index_open` reads, and the addresses of the
        !! pages if the file has no texts: every answer needs some of them,
        !! and they save it a round. Then the pairs of words, which follow the
        !! addresses: a phrase reads those of hundreds of pages from as many
        !! places.
        type(index_t), intent(in) :: index
        type(range_t), allocatable, intent(out) :: ranges(:)
        integer(int64), parameter :: FEW_BYTES = 100       ! of a page without texts
        integer(int64) :: place, length, first, behind, pairs_first
        integer :: level
        logical :: ok
        ranges = [range_t(index%name, index%blocks_bytes, size(index%top, kind=int64), 0)]
        if (index%pages == 0) return
        call index_frame(index, index%pages - 1, place, length, first, behind, ok)
        if (.not. ok .or. place + length > FEW_BYTES * index%pages) return
        ranges = [ranges, range_t(index%name, 0, place + length, 0)]
        pairs_first = place + length
        call index_pairs(index, index%pages - 1, place, length, level, ok)
        if (ok .and. place + length > pairs_first) &
            ranges = [ranges, range_t(index%name, pairs_first, place + length - pairs_first, 0)]
    end subroutine hot_ranges

end module fortsearch_hot
