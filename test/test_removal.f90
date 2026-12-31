program test_removal
    !! Removed pages: answers without them, walking, and merging as if they had never been there.
    use iso_fortran_env, only: int64
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_assert
    use checked_files
    use layered_store
    use made_pages
    implicit none
    type(made_t), allocatable :: pages(:)
    type(layered_t), allocatable :: store
    type(index_t), allocatable :: indexes(:)
    integer, parameter :: BEGIN(4) = [1, 4200, 4301, 4501]

    call checks_begin('removal')
    allocate (pages(4500), store)
    call make_pages(pages)
    call build_files(pages, store, BEGIN, indexes)
    call remove_some(indexes)
    call check_answers('files with removed pages', pages, store, indexes, BEGIN, 20)
    call check_walk(indexes, store)
    call check_merged_removal()
    call check_sites()
    call close_all(indexes)
    call checks_end()

contains

    subroutine remove_some(index)
        type(index_t), intent(inout) :: index(:)
        integer :: f, p
        do f = 1, size(index)
            do p = begin(f), begin(f + 1) - 1
                if (random_below(3) > 0) cycle
                pages(p)%is_removed = .true.
                call index_remove(index(f), int(p - begin(f), int64))
            end do
        end do
    end subroutine remove_some

    subroutine check_walk(index, reader)
        !! Every page of the files with its own address and identity, also those that were removed.
        type(index_t), intent(in) :: index(:)
        type(layered_t), intent(inout) :: reader
        type(walk_t), allocatable :: walk
        type(status_t) :: status
        integer :: f, p, wrong
        logical :: is_there
        p = 0
        wrong = 0
        do f = 1, size(index)
            if (allocated(walk)) deallocate (walk)
            allocate (walk)
            do
                call walk_next(walk, index(f), reader, is_there, status)
                if (.not. is_there) exit
                p = p + 1
                if (walk%address /= pages(p)%page%address .or. walk%identity /= pages(p)%page%identity) wrong = wrong + 1
            end do
            call test_assert(suite, status%ok() .and. walk%page == index(f)%pages, 'walk to the end')
        end do
        call test_assert(suite, p == size(pages) .and. wrong == 0, 'walk through all pages')
    end subroutine check_walk

    subroutine check_merged_removal()
        !! Merging without the removed pages gives the file that a build without them gives.
        type(layered_t), allocatable :: joined, other
        type(made_t), allocatable :: all_pages(:)
        type(index_t), allocatable :: merged(:), built(:)
        integer(int64) :: n
        integer :: p, k
        allocate (joined, other)
        call merge_into(store, indexes, joined, merged)
        call move_alloc(pages, all_pages)
        allocate (pages(count(.not. all_pages%is_removed)))
        k = 0
        do p = 1, size(all_pages)
            if (all_pages(p)%is_removed) cycle
            k = k + 1
            pages(k) = all_pages(p)
        end do
        call build_files(pages, other, [1, size(pages) + 1], built)
        call test_assert(suite, merged(1)%pages == size(pages) .and. built(1)%pages == size(pages), 'removed pages are gone')
        call test_assert(suite, merged(1)%long%count == built(1)%long%count .and. &
            built(1)%long%count > 0, 'same long lists')
        n = built(1)%section(3)
        call test_assert(suite, all(merged(1)%top(:n) == built(1)%top(:n)), 'same times and languages')
        associate (a => merged(1), b => built(1))
            call test_assert(suite, all(a%top(a%section(10) + 1:a%section(11)) == b%top(b%section(10) + 1:b%section(11))), &
                'same filters')
        end associate
        call check_walk(merged, joined)
        call check_answers('merged file without removed pages', pages, joined, merged, [1, size(pages) + 1], 20)
        call close_all(merged)
        call close_all(built)
    end subroutine check_merged_removal

    subroutine check_sites()
        !! Pages of a site each. Most go, their sites too, and the file can be merged again.
        integer, parameter :: ALL = 300, STAY = 20
        type(layered_t), allocatable :: s, once, again
        type(made_t), allocatable :: some(:)
        type(index_t), allocatable :: first(:), second(:), third(:)
        character(len=40) :: address
        integer :: p
        allocate (s, once, again, some(ALL))
        call make_pages(some)
        do p = 1, ALL
            write (address, '(a, i0, a)') 'https://site', p, '.example.org/'
            some(p)%page%address = trim(address)
        end do
        call build_files(some, s, [1, ALL + 1], first)
        call test_assert(suite, index_has_site(first(1), 'site300.example.org') .and. index_has_site(first(1), 'example.org'), &
            'a site and the domain of all')
        call test_assert(suite, .not. (index_has_site(first(1), 'site30') .or. index_has_site(first(1), 'ample.org') .or. &
            index_has_site(first(1), 'site301.example.org')), 'no names that only look alike')
        do p = STAY + 1, ALL
            call index_remove(first(1), int(p - 1, int64))
        end do
        call merge_into(s, first, once, second)
        call test_assert(suite, second(1)%pages == STAY .and. second(1)%sites%count == STAY, 'sites without pages go')
        call test_assert(suite, index_has_site(second(1), 'site20.example.org') .and. &
            .not. index_has_site(second(1), 'site21.example.org'), 'a site without pages is not there')
        call merge_into(once, second, again, third)
        call test_assert(suite, third(1)%pages == STAY, 'a merged file is merged again')
        call close_all(first)
        call close_all(second)
        call close_all(third)
    end subroutine check_sites

end program test_removal
