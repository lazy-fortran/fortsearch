module fortsearch_hits
    !! What an answer shows of a page.
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    use fortzip_unzstd, only: zstd_decompress, zstd_read_work_t
    use fortzip_inflate, only: ZIP_OK
    use fortsearch_bytes, only: read_number, take_text
    use fortsearch_closeness, only: closeness_t, closeness_gain
    use fortsearch_finder, only: finder_t
    use fortsearch_index, only: index_t, index_frame
    use fortsearch_layout, only: record_t, read_record
    use fortsearch_passages, only: passage_t, find_passage, find_marks, MARKS_MAX
    use fortsearch_phrases, only: text_t, meets_phrases, PAGE_TEXTS
    use fortsearch_question, only: question_t
    use fortsearch_reading, only: reading_t, want
    use fortsearch_terms, only: language_name, language_number
    implicit none
    private
    public :: want_text, make_hit, hit_show, page_meets, read_page

    type, public :: opened_t
        !! Texts that were unpacked last, from the place `at`.
        integer(int64) :: at = -1
        integer(int8), allocatable :: texts(:)
        type(zstd_read_work_t), allocatable, private :: work
        type(finder_t), allocatable, private :: finder       ! of the words of the question
    end type opened_t

    type, public :: hit_t
        integer :: file = 0                          ! number of the index file
        integer(int32) :: page = 0                   ! in the file, from 0
        real(real64) :: score = 0
        character(len=:), allocatable :: address, title, identity, passage
        character(len=2) :: language = ''
        integer(int64) :: time = 0                   ! seconds since 1970
        integer :: marks = 0, title_marks = 0
        integer :: mark(2, MARKS_MAX) = 0            ! first and last byte in the passage of words of the question
        integer :: title_mark(2, MARKS_MAX) = 0      ! and in the title
        logical :: has_phrases = .true.              ! false only after `hit_show` with texts that do not have them
    end type hit_t

contains

    subroutine want_text(reading, index, page, at, ok)
        type(reading_t), intent(inout) :: reading
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        integer(int64), intent(out) :: at
        logical, intent(out) :: ok
        integer(int64) :: place, length, first, behind
        at = 0
        call index_frame(index, int(page, int64), place, length, first, behind, ok)
        if (ok) call want(reading, index%name, place, length, 0_int64, at)
    end subroutine want_text

    subroutine open_page(index, page, bytes, at, opened, record, ok)
        !! The record of a page from what `want_text` asked for.
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: at
        type(opened_t), intent(inout) :: opened
        type(record_t), intent(out) :: record
        logical, intent(out) :: ok
        integer(int64) :: place, length, first, behind
        integer :: status
        call index_frame(index, int(page, int64), place, length, first, behind, ok)
        if (.not. ok) return
        if (opened%at /= at) then
            if (.not. allocated(opened%work)) allocate (opened%work)
            call zstd_decompress(bytes(at + 1:at + length), opened%texts, status, opened%work)
            ok = status == ZIP_OK
            opened%at = merge(at, -1_int64, ok)
        end if
        if (ok) call read_page(opened%texts, page - first, record, ok)
    end subroutine open_page

    subroutine make_hit(hit, index, q, weight, bytes, at, opened, ok)
        !! `hit%page` is set. `weight(t)` is that of term t.
        type(hit_t), intent(inout) :: hit
        type(index_t), intent(in) :: index
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: at
        type(opened_t), intent(inout) :: opened
        logical, intent(out) :: ok
        character(len=:), allocatable :: title, body
        type(record_t) :: record
        opened%at = -1                                 ! the last hit may be of another file or round
        call open_page(index, hit%page, bytes, at, opened, record, ok)
        if (.not. ok) return
        call take_text(opened%texts, record%address, hit%address)
        call take_text(opened%texts, record%title, title)
        call take_text(opened%texts, record%identity, hit%identity)
        call take_text(opened%texts, record%body, body)
        hit%time = record%time
        hit%language = language_name(int(record%language))
        call add_texts(hit, q, weight, title, body, opened%finder)
    end subroutine make_hit

    subroutine hit_show(hit, question, weight, title, text, finder, gain)
        !! Title and passage of a hit with their marks, from the texts of the
        !! page. `weight` is that of the answer. If the page does not have the
        !! phrases of the question or has an excluded one, only `has_phrases`
        !! is set. `search` does not know this if the texts are not in the file.
        !! The `finder` is for all hits of one question, and spares work.
        !! `gain` is what the score should get on top for words that stand close together, and for the title.
        type(hit_t), intent(inout) :: hit
        type(question_t), intent(in) :: question
        real(real32), intent(in) :: weight(:)
        character(len=*), intent(in) :: title, text
        type(finder_t), allocatable, intent(inout) :: finder
        real(real64), intent(out), optional :: gain
        type(text_t) :: texts(PAGE_TEXTS)
        if (present(gain)) gain = 0
        if (question%phrases > 0) then
            texts(1)%text = title
            texts(2)%text = ''
            texts(3)%text = text
            texts(4)%text = hit%address
            call meets_phrases(question, weight, texts, language_number(hit%language), hit%has_phrases)
            if (.not. hit%has_phrases) return
        end if
        call add_texts(hit, question, weight, title, text, finder, gain)
    end subroutine hit_show

    subroutine add_texts(hit, question, weight, title, text, finder, gain)
        type(hit_t), intent(inout) :: hit
        type(question_t), intent(in) :: question
        real(real32), intent(in) :: weight(:)
        character(len=*), intent(in) :: title, text
        type(finder_t), allocatable, intent(inout) :: finder
        real(real64), intent(out), optional :: gain
        type(closeness_t), allocatable :: closeness          ! absent without `gain`
        type(passage_t) :: passage
        integer :: language
        language = language_number(hit%language)
        if (present(gain)) allocate (closeness)
        hit%title = title
        call find_marks(title, language, question, weight, finder, passage, closeness)
        hit%title_marks = passage%marks
        hit%title_mark = passage%mark
        call find_passage(text, language, question, weight, finder, passage, closeness)
        hit%passage = text(passage%first:passage%last)
        hit%marks = passage%marks
        hit%mark = passage%mark - passage%first + 1
        if (present(gain)) gain = closeness_gain(closeness)
    end subroutine add_texts

    subroutine page_meets(index, page, q, weight, bytes, at, opened, meets, ok)
        !! Whether the page has the phrases of the question. Without texts in
        !! the file nothing speaks against it.
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        type(question_t), intent(in) :: q
        real(real32), intent(in) :: weight(:)
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int64), intent(in) :: at
        type(opened_t), intent(inout) :: opened
        logical, intent(out) :: meets, ok
        type(text_t) :: text(PAGE_TEXTS)
        type(record_t) :: record
        meets = .false.
        call open_page(index, page, bytes, at, opened, record, ok)
        if (.not. ok) return
        call take_text(opened%texts, record%title, text(1)%text)
        call take_text(opened%texts, record%headings, text(2)%text)
        call take_text(opened%texts, record%body, text(3)%text)
        call take_text(opened%texts, record%address, text(4)%text)
        meets = len(text(1)%text) + len(text(2)%text) + len(text(3)%text) == 0
        if (.not. meets) call meets_phrases(q, weight, text, int(record%language), meets)
    end subroutine page_meets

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

end module fortsearch_hits
