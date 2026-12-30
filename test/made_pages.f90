module made_pages
    !! Pages of random words, and for every question the right answer by the
    !! formula in README.md, from all pages and with real64.
    use iso_fortran_env, only: int64, real64
    use fortsearch, only: page_t
    implicit none
    private
    public :: make_pages, make_task, right_answer, random_below, random_word

    integer, parameter :: FIELDS = 4
    integer, parameter :: HTTPS = 9999, SITE = 10000, DOMAIN = 11000, PATH = 20000, WORDS = 3000
    integer, parameter, public :: SITES = 30, DOMAINS = 7

    type, public :: made_t
        type(page_t) :: page
        integer, allocatable :: word(:, :)         ! by field
        integer :: n(FIELDS) = 0
        integer :: site = 0
        logical :: is_removed = .false.
    end type made_t

    type, public :: task_t
        !! A question as text and as numbers of words. `sign` is ' ', '+' or '-'.
        character(len=:), allocatable :: text
        integer :: n = 0, word(10) = 0
        character(len=1) :: sign(10) = ' '
        integer :: phrase(3) = 0, phrase_n = 0
        character(len=1) :: phrase_sign = ' '
        integer :: site = -1, domain = -1
        character(len=2) :: language = ''
        integer(int64) :: after = 0, before = huge(0_int64)
    end type task_t

contains

    integer function random_below(n)
        integer, intent(in) :: n
        real :: x
        call random_number(x)
        random_below = min(int(x * n), n - 1)
    end function random_below

    integer function random_word(most)
        !! Word n about as often as 1/n.
        integer, intent(in) :: most
        real :: x
        call random_number(x)
        random_word = min(most, int(real(most + 1)**x))
    end function random_word

    function text_of(word) result(text)
        !! A word with digits has no other forms.
        integer, intent(in) :: word
        character(len=:), allocatable :: text
        character(len=12) :: digits
        if (word == HTTPS) then
            text = 'https'
        else if (word >= PATH) then
            write (digits, '(a, i0, a)') 'p', word - PATH, 'z'
            text = trim(digits)
        else if (word >= DOMAIN) then
            write (digits, '(a, i0, a)') 't', word - DOMAIN, 'y'
            text = trim(digits)
        else if (word >= SITE) then
            write (digits, '(a, i0, a)') 's', word - SITE, 'x'
            text = trim(digits)
        else
            write (digits, '(a, i0, a)') 'k', word, 'a'
            text = trim(digits)
        end if
    end function text_of

    subroutine make_pages(pages)
        type(made_t), intent(inout) :: pages(:)
        character(len=2), parameter :: LANGUAGES(4) = ['en', 'de', 'fr', 'xx']
        integer :: p, f, k
        real :: x
        do p = 1, size(pages)
            associate (m => pages(p))
                call random_number(x)
                m%n = [random_below(9), random_below(20), int(3 * 200**x), 4]
                if (random_below(50) == 0) m%n(3) = 0
                if (random_below(60) == 0) m%n(3) = 2500
                if (allocated(m%word)) deallocate (m%word)
                allocate (m%word(maxval(m%n), FIELDS), source=0)
                do f = 1, 3
                    do k = 1, m%n(f)
                        m%word(k, f) = random_word(merge(4, WORDS, m%n(3) == 2500))
                    end do
                end do
                m%site = random_below(SITES)
                m%word(:4, 4) = [HTTPS, SITE + m%site, DOMAIN + mod(m%site, DOMAINS), PATH + p]
                m%page%title = joined(m%word(:m%n(1), 1))
                m%page%headings = joined(m%word(:m%n(2), 2))
                m%page%text = joined(m%word(:m%n(3), 3))
                m%page%address = 'https://'//text_of(m%word(2, 4))//'.'//text_of(m%word(3, 4))//'/'//text_of(m%word(4, 4))
                m%page%identity = text_of(PATH + p)//repeat('#', 20)
                m%page%language = LANGUAGES(1 + random_below(4))
                m%page%time = 60_int64 * random_below(30000000)
            end associate
        end do
    end subroutine make_pages

    function joined(words_) result(text)
        integer, intent(in) :: words_(:)
        character(len=:), allocatable :: text
        character(len=3), parameter :: BETWEEN(4) = [' - ', '   ', ' . ', ', (']
        integer :: k
        text = ''
        do k = 1, size(words_)
            text = text//text_of(words_(k))
            if (k < size(words_)) text = text//BETWEEN(1 + mod(k, 4))
        end do
    end function joined

    subroutine make_task(task)
        type(task_t), intent(out) :: task
        character(len=1), parameter :: SIGNS(5) = ['+', ' ', '-', '+', ' ']
        integer :: k, kind
        kind = random_below(10)
        task%n = 1 + random_below(5)
        task%text = ''
        do k = 1, task%n
            task%word(k) = random_word(merge(20, WORDS, random_below(2) == 0))
            if (random_below(6) == 0) task%word(k) = 1 + random_below(WORDS)
            if (any(task%word(:k - 1) == task%word(k))) task%word(k) = 5000 + k
            if (kind < 4 .and. k > 1) task%sign(k) = SIGNS(1 + random_below(5))
            task%text = task%text//' '//trim(task%sign(k))//text_of(task%word(k))
        end do
        if (kind == 5 .or. kind == 6) then
            task%phrase_n = 2 + random_below(2)
            task%phrase_sign = merge('-', ' ', kind == 6)
            task%text = task%text//' '//trim(task%phrase_sign)//'"'
            do k = 1, task%phrase_n
                task%phrase(k) = 10 - random_word(9)
                if (random_below(2) == 0) task%phrase(k) = 1 + random_below(3)
                task%text = task%text//' '//text_of(task%phrase(k))
            end do
            task%text = task%text//'"'
        end if
        if (kind == 7) then
            task%site = random_below(SITES)
            task%text = task%text//' site:www.'//text_of(SITE + task%site)//'.'//text_of(DOMAIN + mod(task%site, DOMAINS))
        else if (kind == 8) then
            task%domain = random_below(DOMAINS + 1)
            task%language = 'de'
            task%text = task%text//' lang:de site:'//text_of(DOMAIN + task%domain)
        else if (kind == 9) then
            task%after = 946684800_int64            ! 2000-01-01
            task%before = 1277856000_int64          ! 2010-06-30
            task%text = 'after:2000 '//task%text//' before:2010-06-30'
        end if
    end subroutine make_task

    pure integer function down(levels, value)
        integer, intent(in) :: levels(:), value
        down = maxval(levels, mask=levels <= value)
    end function down

    pure function length_levels() result(levels)
        integer :: levels(256), k
        levels(1) = 0
        do k = 2, 256
            levels(k) = levels(k - 1) + max(1, levels(k - 1) / 15)
        end do
    end function length_levels

    pure logical function has_word(m, word)
        type(made_t), intent(in) :: m
        integer, intent(in) :: word
        integer :: f
        has_word = .false.
        do f = 1, FIELDS
            has_word = has_word .or. any(m%word(:m%n(f), f) == word)
        end do
    end function has_word

    pure logical function has_phrase(m, words_)
        type(made_t), intent(in) :: m
        integer, intent(in) :: words_(:)
        integer :: f, k
        has_phrase = .false.
        do f = 1, FIELDS
            do k = 1, m%n(f) - size(words_) + 1
                has_phrase = has_phrase .or. all(m%word(k:k + size(words_) - 1, f) == words_)
            end do
        end do
    end function has_phrase

    pure logical function is_asked_for(m, task)
        !! Everything but the presence of at least one word.
        type(made_t), intent(in) :: m
        type(task_t), intent(in) :: task
        integer :: k
        is_asked_for = .not. m%is_removed .and. m%page%time >= task%after .and. m%page%time < task%before
        if (task%site >= 0) is_asked_for = is_asked_for .and. m%site == task%site
        if (task%domain >= 0) is_asked_for = is_asked_for .and. mod(m%site, DOMAINS) == task%domain
        if (task%language /= '') is_asked_for = is_asked_for .and. m%page%language == task%language
        if (.not. is_asked_for) return
        do k = 1, task%n
            if (task%sign(k) == '+') is_asked_for = is_asked_for .and. has_word(m, task%word(k))
            if (task%sign(k) == '-') is_asked_for = is_asked_for .and. .not. has_word(m, task%word(k))
        end do
        if (task%phrase_n > 0 .and. is_asked_for) &
            is_asked_for = has_phrase(m, task%phrase(:task%phrase_n)) .neqv. task%phrase_sign == '-'
    end function is_asked_for

    subroutine right_answer(pages, task, score)
        !! The score of every page, 0 for those that are no answer.
        type(made_t), intent(in) :: pages(:)
        type(task_t), intent(in) :: task
        real(real64), allocatable, intent(out) :: score(:)
        integer, parameter :: FREQUENCY(16) = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 13, 17, 23, 32, 48, 80]
        real(real64), parameter :: WEIGHT(FIELDS) = [5, 3, 1, 2], USUAL(FIELDS) = [8, 20, 600, 8]
        real(real64), parameter :: SHARE(FIELDS) = [0.5_real64, 0.5_real64, 0.75_real64, 0.5_real64]
        real(real64) :: idf, w
        integer :: k, p, f, with_word, asked(13), n, n_here, lengths(256)
        n = 0
        do k = 1, task%n
            if (task%sign(k) == '-') cycle
            n = n + 1
            asked(n) = task%word(k)
        end do
        if (task%phrase_sign /= '-') then
            ! each word of a phrase is a required word of its own, once
            do k = 1, task%phrase_n
                n = n + 1
                asked(n) = task%phrase(k)
            end do
        end if
        lengths = length_levels()
        allocate (score(size(pages)), source=0.0_real64)
        do k = 1, n
            with_word = 0
            do p = 1, size(pages)
                if (has_word(pages(p), asked(k))) with_word = with_word + 1
            end do
            idf = log(1 + (size(pages) - with_word + 0.5_real64) / (with_word + 0.5_real64))
            do p = 1, size(pages)
                if (.not. has_word(pages(p), asked(k))) cycle
                w = 0
                do f = 1, FIELDS
                    associate (m => pages(p))
                        n_here = count(m%word(:m%n(f), f) == asked(k))
                        if (n_here == 0) cycle
                        w = w + WEIGHT(f) * down(FREQUENCY, n_here) / &
                            (1 - SHARE(f) + SHARE(f) * down(lengths, m%n(f)) / USUAL(f))
                    end associate
                end do
                score(p) = score(p) + idf * w / (1.2_real64 + w)
            end do
        end do
        do p = 1, size(pages)
            if (score(p) > 0) then
                if (.not. is_asked_for(pages(p), task)) score(p) = 0
            end if
        end do
    end subroutine right_answer

end module made_pages
