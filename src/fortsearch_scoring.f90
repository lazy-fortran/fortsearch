module fortsearch_scoring
    !! BM25F (Robertson, Zaragoza 2009): the frequencies of a term in the
    !! fields are weighted and added before they saturate.
    !!
    !!     w = sum over fields f of  weight(f) tf(f) / (1 - b(f) + b(f) length(f) / usual(f))
    !!     impact = w / (k1 + w), rounded to one of 31 levels, each 12 % above
    !!                                the one below
    !!     score = idf impact,  idf = ln(1 + (N - df + 1/2) / (df + 1/2))
    !!
    !! The usual lengths are constants and not means of the collection. So the
    !! impact depends on the page only and is all that the index has to know
    !! of a term in a page. Scores are whole numbers, so that their sum does
    !! not depend on the order.
    use iso_fortran_env, only: int32, int64, real32, real64
    implicit none
    private
    public :: field_gains, impact_level, inverse_frequency, make_scores

    integer, parameter, public :: FIELDS = 4
    integer, parameter, public :: TITLE = 1, HEADING = 2, BODY = 3, ADDRESS = 4
    integer, parameter, public :: IMPACT_LEVELS = 31
    real(real32), parameter, public :: SCORE_UNIT = 2.0_real32**(-20)   ! of a whole number

    real(real64), parameter :: K1 = 2.0_real64
    real(real64), parameter :: LOWEST = 0.03_real64          ! impact of level 1
    real(real64), parameter :: WEIGHT(FIELDS) = [5.0_real64, 3.0_real64, 1.0_real64, 2.0_real64]
    real(real64), parameter :: LENGTH_SHARE(FIELDS) = [0.5_real64, 0.5_real64, 0.75_real64, 0.5_real64]   ! b
    real(real64), parameter :: USUAL_LENGTH(FIELDS) = [8.0_real64, 20.0_real64, 600.0_real64, 8.0_real64]

contains

    pure function field_gains(lengths) result(gain)
        !! What one occurrence in a field of this length adds to w.
        integer, intent(in) :: lengths(FIELDS)
        real(real32) :: gain(FIELDS)
        gain = real(WEIGHT / (1 - LENGTH_SHARE + LENGTH_SHARE * lengths / USUAL_LENGTH), real32)
    end function field_gains

    pure integer function impact_level(frequency, gain) result(level)
        integer(int32), intent(in) :: frequency(FIELDS)
        real(real32), intent(in) :: gain(FIELDS)
        real(real32), parameter :: STEPS = real((IMPACT_LEVELS - 1) / log(LOWEST), real32)
        real(real32) :: w
        w = sum(frequency * gain)
        level = max(1, nint(IMPACT_LEVELS - STEPS * log(w / (real(K1, real32) + w))))
    end function impact_level

    pure real(real32) function inverse_frequency(pages, with_term) result(idf)
        integer(int64), intent(in) :: pages, with_term
        real(real64) :: n, d
        n = real(max(pages, with_term), real64)
        d = real(with_term, real64)
        idf = real(log(1 + (n - d + 0.5_real64) / (d + 0.5_real64)), real32)
    end function inverse_frequency

    pure subroutine make_scores(factor, score)
        !! For each level of the impact. `factor` is weight times idf.
        real(real32), intent(in) :: factor
        integer(int32), intent(out) :: score(0:IMPACT_LEVELS)
        integer :: k
        score(0) = 0
        do k = 1, IMPACT_LEVELS
            score(k) = nint(factor / SCORE_UNIT * LOWEST**(real(IMPACT_LEVELS - k, real64) / (IMPACT_LEVELS - 1)), int32)
        end do
        if (factor > 0) score(1:) = max(score(1:), 1)
    end subroutine make_scores

end module fortsearch_scoring
