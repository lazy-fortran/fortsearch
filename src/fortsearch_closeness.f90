module fortsearch_closeness
    !! What a page gets on top of its score because words that follow each
    !! other in the question stand close together on it, and because its title
    !! has the words of the question and few others. A word as it is written in
    !! the question counts more than its other forms: the stem of `stellarator`
    !! is that of `stellar`. README.md, Ranking, has the equation.
    use iso_fortran_env, only: int64, real64
    use fortsearch_finder, only: finder_t
    use fortsearch_question, only: question_t, GROUPS_MAX, EXCLUDED_GROUP
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: closeness_begin, closeness_pairs, closeness_title, closeness_gain

    integer, parameter, public :: CLOSENESS_BYTES = 40000     ! of a text, in which pairs of words are looked for
    integer, parameter :: FARTHEST = 8                        ! words from one to the other
    real(real64), parameter :: PAIRS = 0.6_real64, HALF = 1.5_real64, TITLE = 0.3_real64, WRITTEN = 0.2_real64

    type, public :: closeness_t
        private
        integer :: words = 0                                  ! of the question, without excluded ones
        integer(int64) :: whole(GROUPS_MAX) = 0, parts(GROUPS_MAX) = 0      ! their units
        real(real64) :: weight(GROUPS_MAX) = 0
        real(real64) :: near(GROUPS_MAX) = 0                  ! near(i): sum over pairs of the words i and i + 1
        real(real64) :: title = 0
        integer(int64) :: written = 0                         ! units that stand somewhere as in the question
    end type closeness_t

contains

    pure subroutine closeness_begin(c, f, q)
        type(closeness_t), intent(out) :: c
        type(finder_t), intent(in) :: f                       ! of the question, for its weights
        type(question_t), intent(in) :: q
        integer :: g, u
        do g = 1, q%groups
            associate (group => q%group(g))
                if (group%role == EXCLUDED_GROUP) cycle
                c%words = c%words + 1
                c%whole(c%words) = ibset(0_int64, group%whole)
                c%weight(c%words) = f%weight(group%whole)
                do u = group%first_part, group%last_part
                    c%parts(c%words) = ibset(c%parts(c%words), u)
                end do
            end associate
        end do
    end subroutine closeness_begin

    pure integer(int64) function words_of(c, units) result(words)
        !! Bit i: a word of the text with these units is word i of the question.
        type(closeness_t), intent(in) :: c
        integer(int64), intent(in) :: units
        integer :: i
        words = 0
        do i = 1, c%words
            if (iand(units, c%whole(i)) /= 0 .or. (c%parts(i) /= 0 .and. iand(units, c%parts(i)) == c%parts(i))) &
                words = ibset(words, i)
        end do
    end function words_of

    pure subroutine closeness_pairs(c, f, text)
        !! `f` has the words of the question in this text.
        type(closeness_t), intent(inout) :: c
        type(finder_t), intent(in) :: f
        character(len=*), intent(in) :: text
        integer(int64) :: words(0:FARTHEST), pairs_here       ! of the last words found
        integer :: place(0:FARTHEST)
        integer :: k, j, i, at
        do k = 1, f%n
            if (f%found(k)%first > CLOSENESS_BYTES) exit
            c%written = ior(c%written, f%found(k)%written)
        end do
        if (c%words < 2) return
        at = 0
        do k = 1, f%n
            if (f%found(k)%first > CLOSENESS_BYTES) exit
            if (k > 1) at = at + 1 + words_between(text, f%found(k - 1)%last + 1, f%found(k)%first - 1)
            associate (own => words(mod(k, FARTHEST + 1)))
                own = words_of(c, f%found(k)%units)
                place(mod(k, FARTHEST + 1)) = at
                do j = k - 1, max(1, k - FARTHEST), -1
                    associate (other => words(mod(j, FARTHEST + 1)), distance => at - place(mod(j, FARTHEST + 1)))
                        if (distance > FARTHEST) exit
                        pairs_here = ior(iand(own, shiftr(other, 1)), iand(other, shiftr(own, 1)))
                        do while (pairs_here /= 0)
                            i = trailz(pairs_here)
                            pairs_here = ibclr(pairs_here, i)
                            c%near(i) = c%near(i) + 1 / real(distance, real64)**2
                        end do
                    end associate
                end do
            end associate
        end do
    end subroutine closeness_pairs

    pure integer function words_between(text, first, last) result(n)
        !! Not counted further than it matters.
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        type(words_t) :: words
        type(word_t) :: word
        do n = 0, FARTHEST - 1
            call next_word(text(first:last), words, word)
            if (word%n == 0) return
        end do
    end function words_between

    pure subroutine closeness_title(c, f, text)
        !! `f` has the words of the question in this title.
        type(closeness_t), intent(inout) :: c
        type(finder_t), intent(in) :: f
        character(len=*), intent(in) :: text
        type(words_t) :: words
        type(word_t) :: word
        integer(int64) :: own, all_own
        integer :: k, i, there, length
        call closeness_pairs(c, f, text)
        there = 0
        all_own = 0
        do k = 1, f%n
            own = words_of(c, f%found(k)%units)
            if (own /= 0) there = there + 1
            all_own = ior(all_own, own)
        end do
        if (there == 0) return
        length = 0
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            length = length + 1
        end do
        c%title = sum(c%weight, mask=[(btest(all_own, i), i=1, GROUPS_MAX)]) * there / length
    end subroutine closeness_title

    pure real(real64) function closeness_gain(c) result(gain)
        type(closeness_t), intent(in) :: c
        integer :: i
        gain = TITLE * c%title + WRITTEN * sum(c%weight, mask=iand(c%whole, c%written) /= 0)
        do i = 1, c%words - 1
            gain = gain + PAIRS * min(c%weight(i), c%weight(i + 1)) * c%near(i) / (c%near(i) + HALF)
        end do
    end function closeness_gain

end module fortsearch_closeness
