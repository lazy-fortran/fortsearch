module fortsearch_phrases
    !! Whether the words of a phrase stand side by side in a page.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_postings, only: block_t, block_reserve, read_pages, read_positions, POSITIONS_MAX
    use fortsearch_question
    use fortsearch_scoring, only: BLOCK_MAX
    use fortsearch_sources, only: source_t, block_with, RARE, IN_BLOCKS
    implicit none
    private
    public :: meets_phrases

    integer, parameter :: FORMS = 4                          ! of a word that are in one page
    integer, parameter :: MOST = FORMS * POSITIONS_MAX

    type :: held_t
        integer :: block = 0
        type(block_t) :: content
    end type held_t

    type, public :: phrase_state_t
        integer :: file = 0
        type(held_t), allocatable :: term(:)
    end type phrase_state_t

contains

    subroutine meets_phrases(state, q, source, file, bytes, page, units, meets, ok)
        !! `units` are those of the page.
        type(phrase_state_t), intent(inout) :: state
        type(question_t), intent(in) :: q
        type(source_t), intent(in) :: source
        integer, intent(in) :: file
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int32), intent(in) :: page
        integer(int64), intent(in) :: units
        logical, intent(out) :: meets
        logical, intent(inout) :: ok
        integer :: k
        logical :: found
        if (.not. allocated(state%term)) allocate (state%term(TERMS_IN_QUESTION))
        if (state%file /= file) state%term%block = 0
        state%file = file
        do k = 1, q%phrases
            call find_phrase(state, q, q%phrase(k), source, bytes, page, units, found, ok)
            meets = found .eqv. q%phrase(k)%role == REQUIRED_GROUP
            if (.not. meets) return
        end do
    end subroutine meets_phrases

    subroutine find_phrase(state, q, phrase, source, bytes, page, units, found, ok)
        !! Keeps the possible places of the first word that fit all others.
        type(phrase_state_t), intent(inout) :: state
        type(question_t), intent(in) :: q
        type(phrase_t), intent(in) :: phrase
        type(source_t), intent(in) :: source
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int32), intent(in) :: page
        integer(int64), intent(in) :: units
        logical, intent(out) :: found
        logical, intent(inout) :: ok
        integer(int32) :: start(MOST), other(MOST)
        integer :: k, i, j, n, m, kept
        found = .false.
        do k = 1, phrase%n
            if (.not. btest(units, phrase%unit(k))) return
        end do
        call places_of(state, q, phrase%unit(1), phrase%place(1), source, bytes, page, start, n, ok)
        do k = 2, phrase%n
            call places_of(state, q, phrase%unit(k), phrase%place(k), source, bytes, page, other, m, ok)
            kept = 0
            j = 1
            do i = 1, n
                do while (j <= m)
                    if (other(j) >= start(i)) exit
                    j = j + 1
                end do
                if (j > m) exit
                if (other(j) /= start(i)) cycle
                kept = kept + 1
                start(kept) = start(i)
            end do
            n = kept
            if (n == 0) return
        end do
        found = n > 0
    end subroutine find_phrase

    subroutine places_of(state, q, unit, shift, source, bytes, page, place, n, ok)
        !! Where forms of the word stand in the page, minus `shift`, sorted.
        type(phrase_state_t), intent(inout) :: state
        type(question_t), intent(in) :: q
        integer, intent(in) :: unit, shift
        type(source_t), intent(in) :: source
        integer(int8), intent(in), contiguous :: bytes(:)
        integer(int32), intent(in) :: page
        integer(int32), intent(out) :: place(MOST)
        integer, intent(out) :: n
        logical, intent(inout) :: ok
        integer :: t, k, b
        n = 0
        do t = 1, q%terms
            if (q%term(t)%unit /= unit) cycle
            if (source%term(t)%kind == RARE) then
                k = findloc(source%term(t)%rare%postings%page(:source%term(t)%rare%postings%n), page, dim=1)
                if (k > 0) call join(source%term(t)%rare, k, shift, place, n)
            else if (source%term(t)%kind == IN_BLOCKS) then
                b = block_with(source%term(t)%blocks, page)
                if (b == 0) cycle
                call hold(state%term(t), source, t, b, bytes, ok)
                associate (content => state%term(t)%content)
                    k = findloc(content%postings%page(:content%postings%n), page, dim=1)
                    if (k > 0) call join(content, k, shift, place, n)
                end associate
            end if
        end do
    end subroutine places_of

    subroutine hold(held, source, t, b, bytes, ok)
        !! Reads the block with its positions, if it is not the one read last.
        type(held_t), intent(inout) :: held
        type(source_t), intent(in) :: source
        integer, intent(in) :: t, b
        integer(int8), intent(in), contiguous :: bytes(:)
        logical, intent(inout) :: ok
        integer(int64) :: place
        integer(int32) :: before
        integer :: n
        logical :: is_good
        if (held%block == b) return
        held%block = b
        call block_reserve(held%content)
        associate (term => source%term(t))
            n = BLOCK_MAX
            if (b == term%blocks%n) n = int(term%blocks%pages - int(b - 1, int64) * BLOCK_MAX)
            before = -1
            if (b > 1) before = term%blocks%last(b - 1)
            place = term%at(b)
            call read_pages(bytes, place, before, n, held%content%postings, is_good)
            place = term%positions_at(b)
            if (is_good) call read_positions(bytes, place, held%content, is_good)
        end associate
        if (is_good) return
        ok = .false.
        held%content%postings%n = 0
    end subroutine hold

    pure subroutine join(block, k, shift, place, n)
        !! Merges the positions of the k-th page of the block into `place(:n)`.
        type(block_t), intent(in) :: block
        integer, intent(in) :: k, shift
        integer(int32), intent(inout) :: place(MOST)
        integer, intent(inout) :: n
        integer :: i, j, w
        i = n
        j = min(block%first(k + 1) - 1, block%first(k) + MOST - n - 1)
        n = n + j - block%first(k) + 1
        do w = n, 1, -1
            if (j < block%first(k)) return
            if (i > 0) then
                if (place(i) > block%position(j) - shift) then
                    place(w) = place(i)
                    i = i - 1
                    cycle
                end if
            end if
            place(w) = block%position(j) - shift
            j = j - 1
        end do
    end subroutine join

end module fortsearch_phrases
