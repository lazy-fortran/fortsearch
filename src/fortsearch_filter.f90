module fortsearch_filter
    !! Whether single pages have the site, language and time asked for.
    use iso_fortran_env, only: int32, int64
    use fortsearch_columns, only: column_group
    use fortsearch_index, only: index_t, is_removed
    use fortsearch_packing, only: PACK_MAX
    use fortsearch_question, only: question_t
    use fortsearch_sources, only: source_t, ALL_PAGES, NO_PAGE
    implicit none
    private
    public :: passes_filter

    type, public :: filter_t
        !! What was read last.
        integer(int64) :: group(3) = -1                        ! of 128 pages
        integer(int64) :: column(PACK_MAX, 3) = 0
        logical :: ok = .true.
    end type filter_t

contains

    logical function passes_filter(f, s, q, index, page) result(passes)
        type(filter_t), intent(inout) :: f
        type(source_t), intent(in) :: s
        type(question_t), intent(in) :: q
        type(index_t), intent(in) :: index
        integer(int32), intent(in) :: page
        integer :: c, k
        integer(int64) :: value
        passes = .true.
        if (.not. s%has_filter) return
        c = page / PACK_MAX
        if (s%passes(c) == ALL_PAGES) return
        if (s%passes(c) == NO_PAGE) passes = .false.
        if (passes) passes = .not. is_removed(index, int(page, int64))
        if (passes .and. q%language /= 0) then
            call value_of(1)
            passes = value == q%language
        end if
        if (passes .and. (q%after > 0 .or. q%before < huge(0_int64))) then
            call value_of(2)
            passes = value * 60 >= q%after .and. value * 60 < q%before
        end if
        if (passes .and. q%sites > 0) then
            call value_of(3)
            passes = .false.
            do k = 1, q%sites
                passes = passes .or. (value >= s%site_first(k) .and. value <= s%site_last(k))
            end do
        end if

    contains

        subroutine value_of(which)
            integer, intent(in) :: which
            logical :: ok
            if (f%group(which) /= c) then
                f%group(which) = c
                select case (which)
                case (1)
                    call column_group(index%top, index%language, int(c, int64), f%column(:, which), ok)
                case (2)
                    call column_group(index%top, index%time, int(c, int64), f%column(:, which), ok)
                case default
                    call column_group(index%top, index%site, int(c, int64), f%column(:, which), ok)
                end select
                f%ok = f%ok .and. ok
            end if
            value = f%column(1 + mod(page, PACK_MAX), which)
        end subroutine value_of

    end function passes_filter

end module fortsearch_filter
