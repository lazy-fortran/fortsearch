module fortsearch_scoring
    !! BM25F (Robertson, Zaragoza 2009): the frequencies of a term in the
    !! fields are weighted and added before they saturate.
    !!
    !!     w = sum over fields f of  weight(f) tf(f) / (1 - b(f) + b(f) length(f) / usual(f))
    !!     impact = w / (k1 + w)
    !!     score = idf impact,  idf = ln(1 + (N - df + 1/2) / (df + 1/2))
    !!
    !! The usual lengths are constants and not means of the collection. So the
    !! impact depends on the page only, and the largest one in a block stays
    !! right when files are merged. Frequencies and lengths are rounded down to
    !! one of 16 and 256 levels. Scores are whole numbers, so that their sum
    !! does not depend on the order.
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    implicit none
    private
    public :: make_scorer, frequency_level, length_level, block_impacts, inverse_frequency, impact_byte

    integer, parameter, public :: FIELDS = 4
    integer, parameter, public :: TITLE = 1, HEADING = 2, BODY = 3, ADDRESS = 4
    integer, parameter, public :: BLOCK_MAX = 128           ! postings
    integer, parameter, public :: LEVELS(0:15) = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 13, 17, 23, 32, 48, 80]
    real(real32), parameter, public :: SCORE_UNIT = 2.0_real32**(-20)   ! of a whole number
    integer, parameter, public :: IMPACT_LEVELS = 255

    real(real64), parameter, public :: K1 = 1.2_real64
    real(real64), parameter, public :: WEIGHT(FIELDS) = [5.0_real64, 3.0_real64, 1.0_real64, 2.0_real64]
    real(real64), parameter, public :: LENGTH_SHARE(FIELDS) = [0.5_real64, 0.5_real64, 0.75_real64, 0.5_real64]   ! b
    real(real64), parameter, public :: USUAL_LENGTH(FIELDS) = [8.0_real64, 20.0_real64, 600.0_real64, 8.0_real64]

    type, public :: scorer_t
        integer :: length(0:255) = 0                        ! levels
        real(real32) :: gain(0:255, FIELDS) = 0             ! weight / (1 - b + b length / usual)
    end type scorer_t

    type, public :: postings_t
        !! Some pages in which a term occurs, by rising number.
        integer :: n = 0
        integer(int32) :: page(BLOCK_MAX) = 0               ! from 0
        logical :: has(FIELDS) = .false.                    ! fields in which it occurs at all
        integer(int32) :: level(BLOCK_MAX, FIELDS) = 0
    end type postings_t

contains

    pure subroutine make_scorer(scorer)
        type(scorer_t), intent(out) :: scorer
        integer :: k, f
        scorer%length(0) = 0
        do k = 1, 255
            scorer%length(k) = scorer%length(k - 1) + max(1, scorer%length(k - 1) / 15)
        end do
        do f = 1, FIELDS
            do k = 0, 255
                scorer%gain(k, f) = real(WEIGHT(f) / (1 - LENGTH_SHARE(f) + LENGTH_SHARE(f) * scorer%length(k) / &
                    USUAL_LENGTH(f)), real32)
            end do
        end do
    end subroutine make_scorer

    pure integer function frequency_level(frequency) result(level)
        integer, intent(in) :: frequency
        level = frequency
        if (frequency <= 8) return
        level = 8
        do while (level < 15)
            if (LEVELS(level + 1) > frequency) return
            level = level + 1
        end do
    end function frequency_level

    pure integer function length_level(scorer, length) result(level)
        type(scorer_t), intent(in) :: scorer
        integer, intent(in) :: length
        integer :: high, middle
        level = 0
        high = 256
        do while (high - level > 1)
            middle = (level + high) / 2
            if (scorer%length(middle) <= length) then
                level = middle
            else
                high = middle
            end if
        end do
    end function length_level

    pure subroutine block_impacts(scorer, lengths, postings, impact)
        !! `lengths(p, f)` is the level of the length of field f in page p.
        type(scorer_t), intent(in) :: scorer
        integer(int8), intent(in), contiguous :: lengths(0:, :)
        type(postings_t), intent(in) :: postings
        real(real32), intent(out) :: impact(BLOCK_MAX)
        real(real32), parameter :: FREQUENCY(0:15) = real(LEVELS, real32)
        integer :: f, k
        impact = 0
        do f = 1, FIELDS
            if (.not. postings%has(f)) cycle
            do k = 1, postings%n
                impact(k) = impact(k) + FREQUENCY(postings%level(k, f)) * &
                    scorer%gain(iand(int(lengths(postings%page(k), f)), 255), f)
            end do
        end do
        impact = impact / (real(K1, real32) + impact)
    end subroutine block_impacts

    pure integer function impact_byte(impact) result(level)
        !! The smallest n from 0 to 255 with impact <= n / 255.
        real(real32), intent(in) :: impact
        level = min(IMPACT_LEVELS, ceiling(impact * IMPACT_LEVELS))
    end function impact_byte

    pure real(real32) function inverse_frequency(pages, with_term) result(idf)
        !! In units of the score.
        integer(int64), intent(in) :: pages, with_term
        real(real64) :: n, d
        n = real(max(pages, with_term), real64)
        d = real(with_term, real64)
        idf = real(log(1 + (n - d + 0.5_real64) / (d + 0.5_real64)), real32) / SCORE_UNIT
    end function inverse_frequency

end module fortsearch_scoring
