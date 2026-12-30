module fortsearch_hits
    !! What an answer shows of a page.
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortzip_unzstd, only: zstd_decompress
    use fortzip_inflate, only: ZIP_OK
    use fortsearch_bytes, only: read_number
    use fortsearch_index, only: index_t, index_frame
    use fortsearch_layout, only: record_t, read_record
    use fortsearch_passages, only: passage_t, find_passage, MARKS_MAX
    use fortsearch_plan, only: order_t, want
    use fortsearch_question, only: question_t
    use fortsearch_terms, only: language_name
    implicit none
    private
    public :: want_text, make_hit, read_page

    type, public :: hit_t
        integer :: file = 0                          ! number of the index file
        integer(int32) :: page = 0                   ! in the file, from 0
        real(real64) :: score = 0
        character(len=:), allocatable :: address, title, identity, passage
        character(len=2) :: language = ''
        integer(int64) :: time = 0                   ! seconds since 1970
        integer :: marks = 0
        integer :: mark(2, MARKS_MAX) = 0            ! first and last byte in the passage of words of the question
    end type hit_t

contains

    subroutine want_text(order, index, page, at, ok)
        type(order_t), intent(inout) :: order
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        integer(int64), intent(out) :: at
        logical, intent(out) :: ok
        integer(int64) :: place, length, first, behind
        at = 0
        call index_frame(index, int(page, int64), place, length, first, behind, ok)
        if (ok) call want(order, index, place, length, 0_int64, at)
    end subroutine want_text

    subroutine make_hit(hit, index, q, weight, bytes, at, ok)
        type(hit_t), intent(inout) :: hit
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: at
        logical, intent(out) :: ok
        integer(int8), allocatable :: texts(:)
        character(len=:), allocatable :: body
        type(record_t) :: record
        type(passage_t) :: passage
        integer(int64) :: place, length, first, behind
        integer :: status
        call index_frame(index, int(hit%page, int64), place, length, first, behind, ok)
        if (.not. ok) return
        call zstd_decompress(bytes(at + 1:at + length), texts, status)
        ok = status == ZIP_OK
        if (ok) call read_page(texts, hit%page - first, record, ok)
        if (.not. ok) return
        call take(texts, record%address, hit%address)
        call take(texts, record%title, hit%title)
        call take(texts, record%identity, hit%identity)
        call take(texts, record%body, body)
        hit%time = record%time
        hit%language = language_name(int(record%language))
        call find_passage(body, int(record%language), q, weight, passage)
        hit%passage = body(passage%first:passage%last)
        hit%marks = passage%marks
        hit%mark = passage%mark - passage%first + 1
    end subroutine make_hit

    pure subroutine read_page(texts, number, record, ok)
        !! The record of page `number` of a frame, from 0.
        integer(int8), intent(in), contiguous :: texts(:)
        integer(int64), intent(in) :: number
        type(record_t), intent(out) :: record
        logical, intent(out) :: ok
        integer(int64) :: place, length, k
        place = 0
        do k = 0, number
            call read_number(texts, place, length)
            ok = length >= 0 .and. length <= size(texts, kind=int64) - place
            if (.not. ok) return
            if (k == number) call read_record(texts, place, record, ok)
            place = place + length
        end do
    end subroutine read_page

    pure subroutine take(bytes, piece, text)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: piece(2)
        character(len=:), allocatable, intent(out) :: text
        integer(int64) :: k
        allocate (character(len=piece(2) - piece(1)) :: text)
        do k = 1, piece(2) - piece(1)
            text(k:k) = char(iand(int(bytes(piece(1) + k)), 255))
        end do
    end subroutine take

end module fortsearch_hits
