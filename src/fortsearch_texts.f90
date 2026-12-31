module fortsearch_texts
    !! The texts of pages that were read for a question.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int32, int64
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_best, only: found_t, best_t, best_open, best_add, best_sort
    use fortsearch_hits, only: want_text, page_meets, opened_t
    use fortsearch_columns, only: column_group
    use fortsearch_index, only: index_t, index_pairs
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_terms, only: ANALYSES, analysis_of
    use fortsearch_pairs, only: wanted_pairs_t, may_have
    use fortsearch_plan, only: plan_t
    use fortsearch_reading, only: want, fetch
    use fortsearch_storage, only: block_reader_t
    implicit none
    private
    public :: place_of, want_texts, check_phrases, find_likely

    integer(int64), parameter :: PAIRS_GAP = 4096              ! bytes read in vain rather than asking twice
    integer(int64), parameter :: TEXTS_FOR_THREAD = 20         ! below it a further thread costs more than it saves

    type :: read_text_t
        integer :: file = 0
        integer(int32) :: page = 0
        integer :: round = 0                     ! in which it was read
        integer(int64) :: at = 0
    end type read_text_t

    type, public :: read_texts_t
        integer :: n = 0
        type(read_text_t), allocatable :: item(:)
    end type read_texts_t

    type :: check_t
        !! What the threads share. Each page is looked at by one of them.
        type(plan_t), pointer :: plan => null()
        type(index_t), pointer :: indexes(:) => null()
        type(read_text_t), allocatable :: text(:)
        logical, allocatable :: meets(:), ok(:)
        type(opened_t), allocatable :: opened(:)               ! for each thread
    end type check_t

contains

    pure integer function place_of(texts, page) result(k)
        !! Behind the last one if the text was not asked for.
        type(read_texts_t), intent(in) :: texts
        type(found_t), intent(in) :: page
        do k = 1, texts%n
            if (texts%item(k)%page == page%page .and. texts%item(k)%file == page%file) return
        end do
    end function place_of

    subroutine want_texts(plan, indexes, pages, texts, status)
        !! In the order of the files, in which neighbours are read together.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(found_t), intent(in) :: pages(:)
        type(read_texts_t), intent(inout) :: texts
        type(status_t), intent(out) :: status
        type(read_text_t), allocatable :: grown(:)
        type(best_t) :: sorted
        integer(int64) :: at
        integer :: k
        logical :: ok
        allocate (grown(texts%n + size(pages)))
        if (texts%n > 0) grown(:texts%n) = texts%item(:texts%n)
        call move_alloc(grown, texts%item)
        call best_open(sorted, size(pages))
        do k = 1, size(pages)
            call best_add(sorted, found_t(0, pages(k)%file, pages(k)%page))
        end do
        call best_sort(sorted)
        do k = 1, sorted%n
            associate (page => sorted%item(k))
                if (place_of(texts, page) <= texts%n) cycle
                call want_text(plan%reading, indexes(page%file), page%page, at, ok)
                if (.not. ok) then
                    status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(indexes(page%file)%name))
                    return
                end if
                texts%n = texts%n + 1
                texts%item(texts%n) = read_text_t(page%file, page%page, plan%reading%rounds + 1, at)
            end associate
        end do
    end subroutine want_texts

    subroutine find_likely(plan, indexes, reader, wanted, pages, likely, status)
        !! Which pages have the pairs of words of the phrases, by their filters.
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        class(block_reader_t), intent(inout) :: reader
        type(wanted_pairs_t), intent(in) :: wanted(ANALYSES)
        type(found_t), intent(in) :: pages(:)
        logical, allocatable, intent(out) :: likely(:)
        type(status_t), intent(out) :: status
        integer(int64) :: at(size(pages)), length(size(pages)), place, language(PACK_MAX)
        integer :: analysis(size(pages)), k, level
        logical :: ok
        allocate (likely(size(pages)), source=.true.)
        if (wanted(1)%n == 0) return
        do k = 1, size(pages)
            associate (index => indexes(pages(k)%file))
                call index_pairs(index, int(pages(k)%page, int64), place, length(k), level, ok)
                if (ok) call column_group(index%top, index%language, int(pages(k)%page / PACK_MAX, int64), language, ok)
                if (.not. ok) then
                    status = status_fail(STD_ERR_FORMAT, 'index file is damaged: '//trim(index%name))
                    return
                end if
                analysis(k) = analysis_of(int(language(mod(pages(k)%page, PACK_MAX) + 1)))
                call want(plan%reading, index%name, place, length(k), PAIRS_GAP, at(k))
            end associate
        end do
        call fetch(plan%reading, reader, status)
        if (.not. status%ok()) return
        do k = 1, size(pages)
            likely(k) = may_have(plan%reading%round(plan%reading%rounds)%bytes(at(k) + 1:at(k) + length(k)), &
                wanted(analysis(k)))
        end do
    end subroutine find_likely

    subroutine check_phrases(plan, indexes, texts, first, meets, status)
        !! Whether the pages of the texts from the number `first` on, which one
        !! round has read, have the phrases of the question.
        type(plan_t), intent(in), target :: plan
        type(index_t), intent(in), target :: indexes(:)
        type(read_texts_t), intent(in) :: texts
        integer, intent(in) :: first
        logical, allocatable, intent(out) :: meets(:)
        type(status_t), intent(out) :: status
        type(check_t), allocatable, target :: check
        integer(int64) :: n
        integer :: threads
        n = texts%n - first + 1
        threads = max(1, parallel_threads(n, TEXTS_FOR_THREAD))
        allocate (check)
        check%text = texts%item(first:texts%n)
        allocate (check%meets(n), check%ok(n), check%opened(threads))
        check%plan => plan
        check%indexes => indexes
        call parallel_do(check_page, n, threads, c_loc(check), uneven=.true.)
        if (.not. all(check%ok)) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
        call move_alloc(check%meets, meets)
    end subroutine check_phrases

    recursive subroutine check_page(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(check_t), pointer :: check
        call c_f_pointer(context, check)
        call check_text(check%plan, check%indexes(check%text(item)%file), check%text(item), check%opened(thread), &
            check%meets(item), check%ok(item))
    end subroutine check_page

    subroutine check_text(plan, index, text, opened, meets, ok)
        !! Apart from `check_page`, since gfortran copies the bytes of a round
        !! that are reached through a pointer.
        type(plan_t), intent(in) :: plan
        type(index_t), intent(in) :: index
        type(read_text_t), intent(in) :: text
        type(opened_t), intent(inout) :: opened
        logical, intent(out) :: meets, ok
        call page_meets(index, text%page, plan%q, plan%factor, plan%reading%round(text%round)%bytes, text%at, opened, meets, ok)
    end subroutine check_text

end module fortsearch_texts
