module fortsearch_texts
    !! The texts of pages that were read for a question.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int32, int64
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortstd_status, only: status_t, status_fail, STD_ERR_FORMAT
    use fortsearch_best, only: best_t, found_t
    use fortsearch_hits, only: want_text, page_meets
    use fortsearch_index, only: index_t
    use fortsearch_plan, only: plan_t
    implicit none
    private
    public :: place_of, want_texts, check_phrases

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

    subroutine want_texts(plan, indexes, best, texts, status)
        type(plan_t), intent(inout) :: plan
        type(index_t), intent(in) :: indexes(:)
        type(best_t), intent(in) :: best
        type(read_texts_t), intent(inout) :: texts
        type(status_t), intent(out) :: status
        type(read_text_t), allocatable :: grown(:)
        integer(int64) :: at
        integer :: k
        logical :: ok
        allocate (grown(texts%n + best%n))
        if (texts%n > 0) grown(:texts%n) = texts%item(:texts%n)
        call move_alloc(grown, texts%item)
        do k = 1, best%n
            associate (page => best%item(k))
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

    subroutine check_phrases(plan, indexes, pages, texts, meets, status)
        !! Whether each of the pages has the phrases of the question.
        type(plan_t), intent(in), target :: plan
        type(index_t), intent(in), target :: indexes(:)
        type(found_t), intent(in) :: pages(:)
        type(read_texts_t), intent(in) :: texts
        logical, allocatable, intent(out) :: meets(:)
        type(status_t), intent(out) :: status
        type(check_t), allocatable, target :: check
        integer(int64) :: n
        integer :: k
        n = size(pages)
        allocate (check)
        allocate (check%text(n), check%meets(n), check%ok(n))
        check%plan => plan
        check%indexes => indexes
        do k = 1, size(pages)
            check%text(k) = texts%item(place_of(texts, pages(k)))
        end do
        call parallel_do(check_page, n, max(1, parallel_threads(n, TEXTS_FOR_THREAD)), c_loc(check))
        if (.not. all(check%ok)) status = status_fail(STD_ERR_FORMAT, 'a block of an index file is damaged')
        call move_alloc(check%meets, meets)
    end subroutine check_phrases

    recursive subroutine check_page(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(check_t), pointer :: check
        associate (unused => thread); end associate
        call c_f_pointer(context, check)
        call check_text(check%plan, check%indexes(check%text(item)%file), check%text(item), check%meets(item), check%ok(item))
    end subroutine check_page

    subroutine check_text(plan, index, text, meets, ok)
        !! Apart from `check_page`, since gfortran copies the bytes of a round
        !! that are reached through a pointer.
        type(plan_t), intent(in) :: plan
        type(index_t), intent(in) :: index
        type(read_text_t), intent(in) :: text
        logical, intent(out) :: meets, ok
        call page_meets(index, text%page, plan%q, plan%factor, plan%reading%round(text%round)%bytes, text%at, meets, ok)
    end subroutine check_text

end module fortsearch_texts
