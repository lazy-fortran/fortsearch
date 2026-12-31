program test_hits
    !! What a hit shows, files without texts or pages, and the memory of a builder.
    use iso_fortran_env, only: int64, real32, real64
    use fortsearch
    use fortsearch_index, only: index_frame
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_test, only: test_assert
    use checked_files
    use layered_store
    use made_pages
    implicit none

    call checks_begin('hits')
    call check_hit()
    call check_own_texts()
    call check_passages()
    call check_gains()
    call check_same_passage()
    call check_empty()
    call check_memory()
    call checks_end()

contains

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
        page%title = 'Ice and Glaciers'
        page%headings = 'double rotation, bool longAngle'
        page%text = repeat('Nothing of interest. ', 40)//'Many glaciers of the Alps are melting faster. '//repeat('The end. ', 40)
        page%identity = 'abc123'
        page%time = 1767225661_int64
        call builder_add(builder, page)
        page%address = 'https://beispiel.at/'
        page%title = 'Berichte'
        page%headings = ''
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
            call test_assert(suite, hit%title_marks == 1 .and. all(hit%title_mark(:, 1) == [9, 16]), 'mark in the title')
            call test_assert(suite, hit%passage(hit%mark(1, 1):hit%mark(2, 1)) == 'glaciers' .and. &
                hit%passage(hit%mark(1, 2):hit%mark(2, 2)) == 'melting', 'marked words')
        end associate
        call question_parse('"bool longangle"', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 1, 'a name in small letters in a phrase')
        call question_parse('Schifffahrten', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 1, 'a compound by its parts')
        call question_parse('+Schifffahrt +Raumfahrt', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, size(answer%hits) == 0, 'a required compound needs all parts')
        call close_all(index)
    end subroutine check_hit

    subroutine check_own_texts()
        !! A file without texts gives the same hits, once the caller brings the texts.
        type(made_t), allocatable :: pages(:)
        type(layered_t), allocatable, target :: s, full
        type(builder_t), allocatable :: builder
        type(index_t), allocatable :: index(:), full_index(:)
        type(question_t), allocatable :: question
        type(answer_t) :: whole, own, refused
        type(status_t) :: status
        type(finder_t), allocatable :: finder, fresh
        type(hit_t) :: alone
        integer(int64) :: place, length, first, behind
        integer :: p, k
        logical :: ok
        allocate (pages(3000), s, full, builder, question)
        call make_pages(pages)
        allocate (s%file(1))
        call builder_open(builder, s%file(1), keep_texts=.false.)
        do p = 1, size(pages)
            call builder_add(builder, pages(p)%page)
        end do
        call builder_finish(builder, status)
        call open_all(s, index)
        call build_files(pages, full, [1, size(pages) + 1], full_index)
        call index_frame(index(1), 100_int64, place, length, first, behind, ok)
        call test_assert(suite, ok .and. first == 96 .and. behind == 128, 'few addresses are unpacked for one')
        call question_parse('k1a "k2a k3a" -"k1a k4a"', question)
        call search(full_index, question, full, whole, status)
        call search(index, question, s, own, status, hits=500)
        call test_assert(suite, size(whole%hits) == HITS .and. size(own%hits) == 500, 'hits without texts')
        call test_assert(suite, all([(own%hits(k)%title//own%hits(k)%passage == '', k=1, 500)]), 'no title and passage')
        p = 0
        do k = 1, 500
            associate (hit => own%hits(k), page => pages(own%hits(k)%page + 1)%page)
                call hit_show(hit, question, own%weight, page%title, page%headings//' . '//page%text, finder)
                if (.not. hit%has_phrases) cycle
                alone = hit
                call hit_show(hit, question, own%weight, page%title, page%text, finder)
                if (allocated(fresh)) deallocate (fresh)
                call hit_show(alone, question, own%weight, page%title, page%text, fresh)
                call test_assert(suite, hit%passage == alone%passage .and. all(hit%mark == alone%mark), &
                    'what a finder knows is right for the next page')
            end associate
            p = p + 1
            associate (hit => own%hits(k), right => whole%hits(p))
                call test_assert(suite, hit%page == right%page .and. hit%title == right%title .and. &
                    hit%passage == right%passage .and. hit%marks == right%marks .and. hit%marks > 0 .and. &
                    all(hit%mark == right%mark) .and. all(hit%title_mark == right%title_mark), 'the same with own texts')
            end associate
            if (p == HITS) exit
        end do
        call test_assert(suite, p == HITS, 'enough hits with the phrases')
        call check_local(s, index)
        call search(full_index, question, full, refused, status, most_bytes=100_int64)
        call test_assert(suite, status%code == STD_ERR_BUSY .and. size(refused%hits) == 0, 'limit of bytes')
        call close_all(index)
        call close_all(full_index)
    end subroutine check_own_texts

    subroutine check_local(s, index)
        !! With the hot ranges here a phrase makes one journey, for its lists.
        type(layered_t), intent(inout), target :: s
        type(index_t), intent(in) :: index(:)
        type(question_t), allocatable :: question
        type(range_t), allocatable :: hot(:)
        type(answer_t) :: answer
        type(status_t) :: status
        integer :: k
        call hot_ranges(index(1), hot)
        call s%keep(0.0)
        do k = 1, size(hot)
            s%is_local(hot(k)%first / PART:(hot(k)%first + hot(k)%length - 1) / PART, 1) = .true.
        end do
        allocate (question)
        call question_parse('"k2a k3a"', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) > 0 .and. s%rounds == 1, 'the filters are in the hot ranges')
        call test_assert(suite, sum(hot%length) < s%file(1)%n / 2, 'the lists of pages are not')
        deallocate (s%is_local)
    end subroutine check_local

    pure integer function index_of(text, part)
        character(len=*), intent(in) :: text, part
        index_of = index(text, part)
    end function index_of

    subroutine check_passages()
        !! Marked words that are written in another way than the question, and
        !! the place where the words stand together.
        character(len=:), allocatable :: text
        text = repeat('Ein Haus. ', 60)//repeat('Etwas anderes. ', 30)//'Das alte Haus am Fluss. '//repeat('Mehr davon. ', 60)
        call check_marks(text, 'de', 'alte Haus', 'alte Haus')
        call check_marks('Viele Häuser und Haeuser, auch Lagerhäusern.', 'de', 'Haus', 'Häuser Haeuser Lagerhäusern')
        call check_marks('Send an e-mail, don''t call readMailFile.', 'en', 'email dont mail', 'e-mail don''t readMailFile')
        call check_marks('東京都の天気 today', 'ja', '天気', '天気')
        call check_marks('東京都の天気予報 today', 'ja', '天気予報', '天気予報')
        call check_marks('Mr. Müller, STRASSE 7', 'en', 'muller strasse', 'Müller STRASSE')
    end subroutine check_passages

    subroutine check_gains()
        !! Calculated by hand with the weights 4, 3 and 2 of the words in
        !! their order: 0.6 min(I_i, I_i+1) a / (a + 1.5) for each pair of
        !! neighbours, 0.3 of the weights in the title times its share of words,
        !! and 0.2 of the weights of words that stand there as in the question.
        call check_gain('ice core data', '', 'The ice core data.', 0.6_real64 * (3 + 2) / 2.5_real64 + 1.8_real64)
        call check_gain('ice core data', '', 'The ice and the core.', 0.6_real64 * 3 / 9 / (1 / 9.0_real64 + 1.5_real64) + 1.4_real64)
        call check_gain('ice core', '', 'Core of ice, and later ice core', &
            0.6_real64 * 3 * 1.3525_real64 / 2.8525_real64 + 1.4_real64)                     ! 1/4 + 1/25 + 1/16 + 1
        call check_gain('ice core data', '', 'Ice data', 1.2_real64)
        call check_gain('ice core', '', 'Ice a b c d e f g core', 0.6_real64 * 3 / 64 / (1 / 64.0_real64 + 1.5_real64) + 1.4_real64)
        call check_gain('ice core', '', 'Ice a b c d e f g h core', 1.4_real64)
        call check_gain('ice core', '', repeat('word ', 7999)//'ice core', 0.6_real64 * 3 / 2.5_real64 + 1.4_real64)
        call check_gain('ice core', '', repeat('word ', 8000)//'ice core', 0.0_real64)
        call check_gain('ice -snow core', '', 'ice core', 0.6_real64 * 2 / 2.5_real64 + 1.2_real64)
        call check_gain('ice', '', 'Ice and ice', 0.8_real64)
        call check_gain('ice', 'Ice and Glaciers', '', 0.3_real64 * 4 / 3 + 0.8_real64)
        call check_gain('ice core data', 'The data of ice', '', 0.3_real64 * (4 + 2) * 2 / 4 + 1.2_real64)
        call check_gain('ice core', 'Ice core', 'ice core', 0.3_real64 * 7 + 0.6_real64 * 3 * 2 / 3.5_real64 + 1.4_real64)
        call check_gain('stellarator', '', 'A stellar wind', 0.0_real64)
        call check_gain('stellarator', '', 'A stellar Stellarator', 0.8_real64)
        call check_gain('"ice core"', '', 'ice of a core', 0.0_real64)
    end subroutine check_gains

    subroutine check_gain(words, title, text, right)
        character(len=*), intent(in) :: words, title, text
        real(real64), intent(in) :: right
        type(question_t), allocatable :: question
        type(finder_t), allocatable :: finder
        type(hit_t) :: hit
        real(real64) :: gain
        allocate (question)
        call question_parse(words//' lang:en', question)
        hit%language = 'en'
        hit%address = ''
        call hit_show(hit, question, 5 - real(question%term%unit, real32), title, text, finder, gain)
        if (abs(gain - right) > 1.0e-12_real64) print '(3a, 2f12.8)', words, ' in ', text(:min(40, len(text))), gain, right
        call test_assert(suite, abs(gain - right) <= 1.0e-12_real64, 'gain of '//words)
    end subroutine check_gain

    subroutine check_same_passage()
        !! The passage does not depend on whether the gain is asked for, for
        !! which more of the text is read.
        type(question_t), allocatable :: question
        type(finder_t), allocatable :: finder
        type(hit_t) :: with, without
        character(len=:), allocatable :: text
        real(real64) :: gain
        allocate (question)
        text = 'Ice of a core. '//repeat('Nothing here. ', 60)//'Ice core, ice core. '//repeat('The end. ', 60)
        call question_parse('ice core', question)
        with%language = 'en'
        without%language = 'en'
        call hit_show(with, question, question%term%weight, 'Ice', text, finder, gain)
        call hit_show(without, question, question%term%weight, 'Ice', text, finder)
        call test_assert(suite, index_of(without%passage, 'Ice of a core.') == 1, 'the first place with all words')
        call test_assert(suite, with%passage == without%passage .and. all(with%mark == without%mark), 'the same passage')
    end subroutine check_same_passage

    subroutine check_marks(text, language, words, marked)
        use fortsearch_passages, only: passage_t, find_passage
        use fortsearch_terms, only: language_number
        character(len=*), intent(in) :: text, language, words, marked
        type(question_t), allocatable :: question
        type(passage_t) :: passage
        type(finder_t), allocatable :: finder
        character(len=:), allocatable :: found
        integer :: k
        allocate (question)
        call question_parse(words//' lang:'//language, question)
        call find_passage(text, language_number(language), question, question%term%weight, finder, passage)
        found = ''
        do k = 1, passage%marks
            found = found//' '//text(passage%mark(1, k):passage%mark(2, k))
        end do
        if (found /= ' '//marked) print '(4a)', words, ':', found, ' instead of '//marked
        call test_assert(suite, found == ' '//marked, 'marks of '//words)
    end subroutine check_marks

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
        call search(index, question, s, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) == 0, 'an empty question')
        call question_parse('-k1a "" + - "', question)
        call search(index, question, s, answer, status)
        call test_assert(suite, status%ok() .and. size(answer%hits) == 0, 'only an excluded word')
        call close_all(index)
    end subroutine check_empty

    subroutine check_memory()
        !! Words that come once cost memory too: a table of the words and one
        !! of their terms, each with a place of 8 bytes and at least two
        !! numbers of 8 bytes, the letters, a chain and three counts.
        type(layered_t), allocatable :: s
        type(builder_t), allocatable :: builder
        type(page_t) :: page
        character(len=12) :: word
        integer(int64) :: before
        integer :: p, k
        integer, parameter :: LEAST = 2 * 24 + 12 + 24 + 12
        allocate (s, builder)
        allocate (s%file(1))
        call builder_open(builder, s%file(1))
        page%address = 'https://a.example/'
        page%title = ''
        page%headings = ''
        page%identity = 'x'
        before = builder_bytes(builder)
        do p = 1, 100
            page%text = ''
            do k = 1, 1000
                write (word, '(a, i11.11)') 'w', 1000 * p + k
                page%text = page%text//' '//word
            end do
            call builder_add(builder, page)
        end do
        call test_assert(suite, builder_bytes(builder) - before > 100000 * LEAST, 'the memory of rare words counts')
    end subroutine check_memory

end program test_hits
