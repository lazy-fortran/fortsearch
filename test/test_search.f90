program test_search
    !! Answers from index files against scores of all pages, whichever blocks
    !! are local, from one file or several, before and after merging.
    !! With an argument: other random numbers, and that many damaged files.
    use iso_fortran_env, only: int8, int64, real64
    use fortsearch
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use layered_store
    use made_pages
    implicit none
    integer, parameter :: FILES = 3, HITS = 10
    type(test_suite_t) :: suite
    type(made_t), allocatable :: pages(:)
    type(layered_t), allocatable :: store, joined, other
    type(index_t), allocatable :: indexes(:), one(:)
    integer :: begin(FILES + 1), whole(2)

    integer :: damaged = 150
    character(len=20) :: argument

    call test_suite_init(suite, 'search')
    call random_init(command_argument_count() == 0, .false.)
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        read (argument, *) damaged
    end if
    call check_all()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check_all()
        allocate (pages(4500), store, joined, other)
        call make_pages(pages)
        begin = [1, 4200, 4301, 4501]
        whole = [1, 4501]
        call build_files(store, begin, indexes)
        call check_answers('files', store, indexes, begin, 60)
        call merge_into(store, indexes, joined, one)
        call check_answers('merged file', joined, one, whole, 30)
        call remove_some(indexes)
        call check_answers('files with removed pages', store, indexes, begin, 30)
        call check_merged_removal()
        call check_hit()
        call check_empty()
        call check_damaged_files()
        call close_all(indexes)
        call close_all(one)
        deallocate (pages, store, joined, other)
    end subroutine check_all

    subroutine close_all(index)
        type(index_t), allocatable, intent(inout) :: index(:)
        integer :: f
        do f = 1, size(index)
            call index_close(index(f))
        end do
        deallocate (index)
    end subroutine close_all

    subroutine build_files(s, first, index)
        !! File f has the pages from first(f) to first(f + 1) - 1.
        type(layered_t), intent(inout), target :: s
        integer, intent(in) :: first(:)
        type(index_t), allocatable, intent(out) :: index(:)
        type(builder_t), allocatable :: builder
        type(status_t) :: status
        integer :: f, p
        allocate (s%file(size(first) - 1))
        do f = 1, size(s%file)
            allocate (builder)
            call builder_open(builder, s%file(f))
            do p = first(f), first(f + 1) - 1
                call builder_add(builder, pages(p)%page)
            end do
            call builder_finish(builder, status)
            call test_assert(suite, status%ok(), 'building')
            deallocate (builder)
        end do
        call open_all(s, index)
    end subroutine build_files

    subroutine open_all(s, index)
        type(layered_t), intent(inout) :: s
        type(index_t), allocatable, intent(out) :: index(:)
        type(status_t) :: status
        integer :: f
        allocate (index(size(s%file)))
        do f = 1, size(index)
            call index_open(index(f), s, achar(48 + f), s%file(f)%n, status)
            call test_assert(suite, status%ok(), 'opening')
        end do
    end subroutine open_all

    subroutine merge_into(from, index, to, merged)
        type(layered_t), intent(inout) :: from
        type(index_t), intent(in) :: index(:)
        type(layered_t), intent(inout), target :: to
        type(index_t), allocatable, intent(out) :: merged(:)
        type(status_t) :: status
        if (allocated(to%file)) deallocate (to%file)
        allocate (to%file(1))
        call merge_indexes(index, from, to%file(1), status)
        call test_assert(suite, status%ok(), 'merging')
        call open_all(to, merged)
    end subroutine merge_into

    subroutine check_answers(name, s, index, first, tasks)
        character(len=*), intent(in) :: name
        type(layered_t), intent(inout) :: s
        type(index_t), intent(in) :: index(:)
        integer, intent(in) :: first(:), tasks
        real, parameter :: SHARE(4) = [0.0, 1.0, 0.5, 0.95]
        type(task_t) :: task
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        real(real64), allocatable :: score(:)
        integer :: k, j, most_rounds
        integer(int64) :: eager
        logical :: right, ok
        allocate (question)
        ok = .true.
        most_rounds = 0
        do k = 1, tasks
            call make_task(task)
            call question_parse(task%text, question)
            call right_answer(pages, task, score)
            do j = 1, size(SHARE)
                call s%keep(SHARE(j))
                eager = merge(0_int64, 1000000_int64, j <= 2)
                call search(index, question, s, answer, status, hits=HITS, eager_bytes=eager)
                right = status%ok()
                if (right) call compare(answer, score, first, right)
                most_rounds = max(most_rounds, s%calls, s%rounds)
                if (SHARE(j) >= 1.0) right = right .and. s%rounds == 0
                if (.not. right .and. ok) print '(5a, f5.2)', name, ', wrong: ', task%text, ' ', ' local share', SHARE(j)
                ok = ok .and. right
            end do
        end do
        call test_assert(suite, ok, 'answers from '//name)
        call test_assert(suite, most_rounds == 2, 'two rounds at most from '//name)
    end subroutine check_answers

    subroutine compare(answer, score, first, right)
        !! The hits have the largest scores, by falling score, each once.
        type(answer_t), intent(in) :: answer
        real(real64), intent(in) :: score(:)
        integer, intent(in) :: first(:)
        logical, intent(out) :: right
        real(real64), parameter :: TOLERANCE = 1.0e-4_real64      ! 10 words, each rounded to 1e-6 and with real32
        logical :: is_free(size(score))
        integer :: k, p
        right = size(answer%hits) == min(HITS, count(score > 0))
        if (.not. right) return
        is_free = .true.
        do k = 1, size(answer%hits)
            associate (hit => answer%hits(k))
                p = first(hit%file) + hit%page
                right = right .and. is_free(p) .and. abs(hit%score - score(p)) < TOLERANCE
                right = right .and. abs(hit%score - maxval(score, mask=is_free)) < TOLERANCE
                right = right .and. hit%address == pages(p)%page%address .and. hit%title == pages(p)%page%title
                is_free(p) = .false.
            end associate
        end do
    end subroutine compare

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

    subroutine check_merged_removal()
        !! Merging without the removed pages gives the file that a build without them gives.
        type(made_t), allocatable :: all_pages(:)
        type(index_t), allocatable :: merged(:), built(:)
        integer(int64) :: n
        integer :: p, k
        call merge_into(store, indexes, joined, merged)
        call move_alloc(pages, all_pages)
        allocate (pages(count(.not. all_pages%is_removed)))
        k = 0
        do p = 1, size(all_pages)
            if (all_pages(p)%is_removed) cycle
            k = k + 1
            pages(k) = all_pages(p)
        end do
        call build_files(other, [1, size(pages) + 1], built)
        call test_assert(suite, merged(1)%pages == size(pages) .and. built(1)%pages == size(pages), 'removed pages are gone')
        call test_assert(suite, merged(1)%common%count == built(1)%common%count .and. &
            merged(1)%section(9) - merged(1)%section(8) == built(1)%section(9) - built(1)%section(8), 'same common terms')
        n = built(1)%section(4)
        call test_assert(suite, all(merged(1)%top(:n) == built(1)%top(:n)), 'same lengths, times and languages')
        call check_answers('merged file without removed pages', joined, merged, [1, size(pages) + 1], 30)
        call close_all(merged)
        call close_all(built)
    end subroutine check_merged_removal

    subroutine check_hit()
        !! What a hit shows, and passages with their marks.
        type(layered_t), allocatable, target :: s
        type(builder_t), allocatable :: builder
        type(index_t), allocatable :: index(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        type(page_t) :: page
        allocate (s, builder, question)
        allocate (s%file(1))
        call builder_open(builder, s%file(1))
        page%address = 'https://www.example.org/reports/ice'
        page%title = 'Reports'
        page%headings = ''
        page%text = repeat('Nothing of interest. ', 60)//'Many glaciers of the Alps are melting faster. '//repeat('The end. ', 60)
        page%identity = 'abc123'
        page%time = 1767225661_int64
        call builder_add(builder, page)
        page%address = 'https://beispiel.at/'
        page%text = 'Die Donaudampfschifffahrt ist nicht nur auf der Donau und in der Stadt bekannt.'
        call builder_add(builder, page)
        call builder_finish(builder, status)
        call open_all(s, index)
        call question_parse('glacier melts', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 1, 'one hit')
        associate (hit => answer%hits(1))
            call test_assert(suite, hit%address == 'https://www.example.org/reports/ice' .and. hit%identity == 'abc123' .and. &
                hit%time == 1767225661_int64 .and. hit%language == 'en', 'address, hash, time and language')
            call test_assert(suite, index_of(hit%passage, 'Many glaciers') == 1, 'passage begins with the sentence')
            call test_assert(suite, hit%marks == 2, 'two marks')
            call test_assert(suite, hit%passage(hit%mark(1, 1):hit%mark(2, 1)) == 'glaciers' .and. &
                hit%passage(hit%mark(1, 2):hit%mark(2, 2)) == 'melting', 'marked words')
        end associate
        call question_parse('Schifffahrten', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 1, 'a compound by its parts')
        call question_parse('+Schifffahrt +Raumfahrt', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 0, 'a required compound needs all parts')
        call question_parse('the of', question)
        call search(index, question, s, answer, status, most_bytes=0_int64)
        call test_assert(suite, status%ok(), 'rare terms are always read')
        call question_parse('k1a k2a', question)
        call search(one, question, joined, answer, status, most_bytes=100_int64)
        call test_assert(suite, status%code == STD_ERR_BUSY .and. size(answer%hits) == 0, 'limit of bytes')
        call close_all(index)
    end subroutine check_hit

    pure integer function index_of(text, part)
        character(len=*), intent(in) :: text, part
        index_of = index(text, part)
    end function index_of

    subroutine check_empty()
        type(layered_t), allocatable, target :: s
        type(builder_t), allocatable :: builder
        type(index_t), allocatable :: index(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        allocate (s, builder, question)
        allocate (s%file(1))
        call builder_open(builder, s%file(1))
        call builder_finish(builder, status)
        call open_all(s, index)
        call question_parse('word site:a.b +c', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) == 0, 'a file without pages')
        call question_parse('', question)
        call search(indexes, question, store, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) == 0, 'an empty question')
        call question_parse('-k1a "" + - "', question)
        call search(indexes, question, store, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) == 0, 'only an excluded word')
        call close_all(index)
    end subroutine check_empty

    subroutine check_damaged_files()
        !! Changed bytes give a status or another answer, never a read outside
        !! of an array, which the checks of the compiler would find.
        type(layered_t), allocatable, target :: s, target_store
        type(index_t), allocatable :: index(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        type(task_t) :: task
        integer(int8), allocatable :: good(:)
        integer(int64) :: place, n
        integer :: round, k
        allocate (question, s)
        call build_files(s, [1, 300], index)
        n = s%file(1)%n
        good = s%file(1)%bytes(:n)
        call close_all(index)
        do round = 1, damaged
            s%file(1)%bytes(:n) = good
            do k = 1, 1 + random_below(8)
                place = 1 + random_below(int(n))
                if (random_below(2) == 0) place = index_place(good, n)
                s%file(1)%bytes(place) = int(random_below(256) - 128, int8)
            end do
            allocate (index(1))
            call index_open(index(1), s, '1', n, status)
            if (status%ok()) then
                do k = 1, 5
                    call make_task(task)
                    call question_parse(task%text, question)
                    call search(index, question, s, answer, status)
                end do
                allocate (target_store)
                allocate (target_store%file(1))
                call merge_indexes(index, s, target_store%file(1), status)
                deallocate (target_store)
                call index_close(index(1))
            end if
            deallocate (index)
        end do
        call test_assert(suite, .true., 'damaged files')
    end subroutine check_damaged_files

    integer(int64) function index_place(bytes, n)
        !! Somewhere in the local part, whose place is in the footer.
        use fortsearch_bytes, only: long_at
        integer(int8), intent(in) :: bytes(:)
        integer(int64), intent(in) :: n
        integer(int64) :: first
        first = long_at(bytes, n - FOOTER_BYTES + 8)
        index_place = first + 1 + random_below(int(n - first))
    end function index_place

end program test_search
