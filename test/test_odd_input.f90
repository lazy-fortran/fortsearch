program test_odd_input
    !! Pages and questions of any bytes: broken UTF-8, all scripts, very long
    !! words, signs of the language of questions at wrong places. Words next
    !! to them are found all the same, and marks lie in what they mark.
    !! With an argument: other random numbers, and that many questions.
    use iso_fortran_env, only: int64
    use fortsearch
    use fortstd_status, only: status_t
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, test_suite_exit
    use layered_store
    use made_pages, only: random_below
    implicit none
    integer, parameter :: PAGES = 300
    type(test_suite_t) :: suite
    type(layered_t), allocatable, target :: s
    type(index_t) :: file(1)
    type(page_t) :: page(PAGES)
    character(len=20) :: argument
    integer :: questions = 600

    call test_suite_init(suite, 'odd input')
    call random_init(command_argument_count() == 0, .false.)
    if (command_argument_count() > 0) then
        call get_command_argument(1, argument)
        read (argument, *) questions
    end if
    allocate (s)
    call build_pages()
    call find_each_page()
    call ask_anything()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine build_pages()
        type(builder_t), allocatable :: builder
        type(status_t) :: status
        integer :: k
        allocate (builder, s%file(1))
        call builder_open(builder, s%file(1))
        do k = 1, PAGES
            page(k)%address = odd_text(2)
            page(k)%title = odd_text(3)//' '//own_word(k, 't')//' '//odd_text(3)
            page(k)%headings = odd_text(random_below(3))
            page(k)%text = odd_text(30)//' '//own_word(k, 'x')//' '//odd_text(10)
            page(k)%identity = odd_text(1)
            page(k)%language = odd_bytes(random_below(4))
            page(k)%time = huge(0_int64) / (1 + random_below(100000)) * (random_below(3) - 1)
            call builder_add(builder, page(k))
        end do
        call builder_finish(builder, status)
        call test_assert(suite, status%ok(), 'building')
        call index_open(file(1), s, '1', s%file(1)%n, status)
        call test_assert(suite, status%ok() .and. file(1)%pages == PAGES, 'opening')
    end subroutine build_pages

    subroutine find_each_page()
        !! By a word in the title and by one in the text.
        integer :: k, wrong
        wrong = 0
        do k = 1, PAGES
            if (.not. is_found(own_word(k, 't'), k)) wrong = wrong + 1
            if (.not. is_found('+'//own_word(k, 'x'), k)) wrong = wrong + 1
            if (.not. is_found(' "'//own_word(k, 'x')//'"', k)) wrong = wrong + 1
        end do
        if (wrong > 0) print '(i0, a)', wrong, ' words not found'
        call test_assert(suite, wrong == 0, 'words between odd ones')
    end subroutine find_each_page

    logical function is_found(text, k)
        !! Only this page, as it was given.
        character(len=*), intent(in) :: text
        integer, intent(in) :: k
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        allocate (question)
        call question_parse(text, question)
        call search(file, question, s, answer, status)
        is_found = status%ok() .and. size(answer%hits) == 1
        if (.not. is_found) return
        associate (hit => answer%hits(1))
            is_found = hit%page == k - 1 .and. hit%address == page(k)%address .and. hit%title == page(k)%title .and. &
                hit%identity == page(k)%identity .and. hit%marks + hit%title_marks > 0 .and. has_good_marks(hit)
        end associate
    end function is_found

    pure logical function has_good_marks(hit)
        type(hit_t), intent(in) :: hit
        has_good_marks = are_good(hit%mark(:, :hit%marks), len(hit%passage)) .and. &
            are_good(hit%title_mark(:, :hit%title_marks), len(hit%title))
    end function has_good_marks

    pure logical function are_good(mark, n)
        !! In the text, not empty, one behind the other.
        integer, intent(in) :: mark(:, :), n
        integer :: k, before
        are_good = .true.
        before = 0
        do k = 1, size(mark, 2)
            are_good = are_good .and. mark(1, k) > before .and. mark(2, k) >= mark(1, k) .and. mark(2, k) <= n
            before = mark(2, k)
        end do
    end function are_good

    subroutine ask_anything()
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        integer :: k, j, answered
        logical :: is_good
        allocate (question)
        is_good = .true.
        answered = 0
        do k = 1, questions
            call question_parse(odd_question(), question)
            call search(file, question, s, answer, status, hits=1 + random_below(20))
            is_good = is_good .and. status%ok()
            do j = 1, size(answer%hits)
                is_good = is_good .and. has_good_marks(answer%hits(j)) .and. answer%hits(j)%score > 0
            end do
            if (size(answer%hits) > 0) answered = answered + 1
        end do
        call test_assert(suite, is_good, 'any question is answered')
        call test_assert(suite, answered > questions / 10, 'some of them with hits')
    end subroutine ask_anything

    function odd_question() result(text)
        character(len=:), allocatable :: text
        character(len=8), parameter :: SIGNS(12) = [character(len=8) :: '+', '-', '"', ' "', '" ', 'site:', 'lang:', 'after:', &
            'before:', '-"', '+"', ':']
        integer :: k, p
        text = ''
        do k = 1, random_below(12)
            select case (random_below(4))
            case (0)
                text = text//trim(SIGNS(1 + random_below(size(SIGNS))))
            case (1)
                text = text//' '//odd_word()
            case (2)
                text = text//' '//own_word(1 + random_below(PAGES), 'x')
            case (3)                                       ! a piece of a page, also from the middle of a letter
                p = 1 + random_below(PAGES)
                text = text//' '//piece(page(p)%text)
            end select
        end do
        if (random_below(100) == 0) text = repeat(text//' ', 200)
    end function odd_question

    function piece(text) result(part)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: part
        integer :: first
        first = 1 + random_below(len(text))
        part = text(first:min(len(text), first + random_below(60)))
    end function piece

    function own_word(k, kind) result(word)
        integer, intent(in) :: k
        character(len=1), intent(in) :: kind
        character(len=6) :: word
        write (word, '(a1, i0.4, a1)') 'q', k, kind
    end function own_word

    function odd_text(words) result(text)
        integer, intent(in) :: words
        character(len=:), allocatable :: text
        character(len=2), parameter :: BETWEEN(6) = [character(len=2) :: ' ', '. ', achar(10), '((', ' -', '  ']
        integer :: k
        text = ''
        do k = 1, words
            text = text//odd_word()//BETWEEN(1 + random_below(6))
        end do
    end function odd_text

    function odd_word() result(word)
        character(len=:), allocatable :: word
        integer :: k
        select case (random_below(8))
        case (0)
            word = odd_bytes(1 + random_below(12))
        case (1)
            word = odd_bytes(1 + random_below(300))
        case (2)                                           ! one word of thousands of letters
            word = repeat(achar(97 + random_below(26))//achar(97 + random_below(26)), 1 + random_below(3000))
        case (3)                                           ! names of many parts
            word = repeat('aB_7.'//achar(97 + random_below(26)), 1 + random_below(40))
        case (4)
            word = repeat('donau'//'dampf'//'schiff', 1 + random_below(20))
        case default                                       ! letters side by side in one script
            word = ''
            k = random_below(1114112)
            if (random_below(3) > 0) k = random_below(65536)
            do while (random_below(8) > 0)
                word = word//encoded(k + random_below(30))
            end do
        end select
    end function odd_word

    function odd_bytes(n) result(text)
        integer, intent(in) :: n
        character(len=:), allocatable :: text
        integer :: k
        allocate (character(len=n) :: text)
        do k = 1, n
            text(k:k) = achar(random_below(256))
        end do
    end function odd_bytes

    pure function encoded(code) result(c)
        !! UTF-8, also of surrogates and of what is behind the last character.
        integer, intent(in) :: code
        character(len=:), allocatable :: c
        if (code < 128) then
            c = achar(code)
        else if (code < 2048) then
            c = achar(192 + code / 64)//achar(128 + mod(code, 64))
        else if (code < 65536) then
            c = achar(224 + code / 4096)//achar(128 + mod(code / 64, 64))//achar(128 + mod(code, 64))
        else
            c = achar(240 + code / 262144)//achar(128 + mod(code / 4096, 64))//achar(128 + mod(code / 64, 64))// &
                achar(128 + mod(code, 64))
        end if
    end function encoded

end program test_odd_input
