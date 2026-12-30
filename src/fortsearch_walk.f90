module fortsearch_walk
    !! All pages of an index file in their order, for a caller who has to find
    !! those to be removed before a merge.
    use iso_fortran_env, only: int8, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortzip_unzstd, only: zstd_decompress
    use fortzip_inflate, only: ZIP_OK
    use fortsearch_bytes, only: read_number, take_text
    use fortsearch_cursor, only: window_t, window_read
    use fortsearch_index, only: index_t, index_frame
    use fortsearch_layout, only: record_t, read_record
    use fortsearch_storage, only: block_reader_t
    implicit none
    private
    public :: walk_next

    type, public :: walk_t
        !! A new one begins at the first page.
        integer(int64) :: page = -1                      ! the present one, as `index_remove` wants it
        character(len=:), allocatable :: address, identity
        integer(int64), private :: behind = 0            ! page behind those in `texts`
        integer(int64), private :: at = 0
        integer(int8), allocatable, private :: texts(:)
        type(window_t), private :: window
    end type walk_t

contains

    subroutine walk_next(walk, index, reader, is_there, status)
        !! Goes to the next page. `is_there` is false behind the last.
        type(walk_t), intent(inout) :: walk
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        logical, intent(out) :: is_there
        type(status_t), intent(out) :: status
        type(record_t) :: record
        integer(int64) :: length
        logical :: ok
        walk%page = walk%page + 1
        is_there = walk%page < index%pages
        if (.not. is_there) return
        ok = .true.
        if (walk%page == walk%behind) call next_frame(walk, index, reader, ok, status)
        if (ok) then
            call read_number(walk%texts, walk%at, length)
            ok = length >= 0 .and. length <= size(walk%texts, kind=int64) - walk%at
        end if
        if (ok) call read_record(walk%texts, walk%at, record, ok)
        if (ok) then
            call take_text(walk%texts, record%address, walk%address)
            call take_text(walk%texts, record%identity, walk%identity)
        else if (status%ok()) then
            status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
        end if
        is_there = status%ok()
    end subroutine walk_next

    subroutine next_frame(walk, index, reader, ok, status)
        type(walk_t), intent(inout) :: walk
        type(index_t), intent(in) :: index
        class(block_reader_t), intent(inout) :: reader
        logical, intent(out) :: ok
        type(status_t), intent(inout) :: status
        integer(int64) :: place, length, first, at
        integer :: result
        call index_frame(index, walk%page, place, length, first, walk%behind, ok)
        ok = ok .and. first == walk%page
        if (ok) call window_read(walk%window, index, reader, place, length, at, status)
        ok = ok .and. status%ok()
        if (.not. ok) return
        call zstd_decompress(walk%window%bytes(at + 1:at + length), walk%texts, result)
        ok = result == ZIP_OK
        walk%at = 0
    end subroutine next_frame

end module fortsearch_walk
