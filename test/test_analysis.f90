program test_analysis
    !! Words, stems, parts of compounds and languages.
    !! `test_analysis FOLDER` compares the vocabulary of Snowball in
    !! english.voc.txt, english.output.txt, german.voc.txt and german.output.txt.
    use fortsearch_language, only: guess_language
    use fortsearch_terms
    use fortsearch_words, only: words_t, word_t, next_word
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_assert_equal_str, test_suite_summary, &
        test_suite_exit
    use snowball_words
    implicit none
    type(test_suite_t) :: suite
    character(len=500) :: folder
    integer :: k, l

    call test_suite_init(suite, 'analysis')
    do k = 1, size(ENGLISH_PAIRS)
        l = index(ENGLISH_PAIRS(k), ' ')
        call check_stem(ENGLISH_PAIRS(k) (:l - 1), trim(ENGLISH_PAIRS(k) (l + 1:)), 'en')
    end do
    do k = 1, size(GERMAN_PAIRS)
        l = index(GERMAN_PAIRS(k), ' ')
        call check_stem(GERMAN_PAIRS(k) (:l - 1), trim(GERMAN_PAIRS(k) (l + 1:)), 'de')
    end do
    call check_words()
    call check_parts()
    call check_languages()
    if (command_argument_count() > 0) then
        call get_command_argument(1, folder)
        call check_file('english', 'en')
        call check_file('german', 'de')
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine check_stem(word, stem, language)
        !! Apostrophes are left out of terms.
        character(len=*), intent(in) :: word, stem, language
        type(terms_t) :: terms
        character(len=60) :: expected
        integer :: j, n
        call terms_of_word(word, language_number(language), terms)
        expected = ''
        n = 0
        do j = 1, len(stem)
            if (stem(j:j) == "'") cycle
            n = n + 1
            expected(n:n) = stem(j:j)
        end do
        call test_assert_equal_str(suite, trim(expected), terms%text(1) (:terms%n(1)), 'stem of '//word)
    end subroutine check_stem

    subroutine check_file(name, language)
        character(len=*), intent(in) :: name, language
        type(terms_t) :: terms
        character(len=200) :: word, stem
        integer :: words, stems, io, wrong
        wrong = 0
        open (newunit=words, file=trim(folder)//'/'//name//'.voc.txt', status='old', action='read')
        open (newunit=stems, file=trim(folder)//'/'//name//'.output.txt', status='old', action='read')
        do
            read (words, '(a)', iostat=io) word
            if (io /= 0) exit
            read (stems, '(a)') stem
            if (verify(trim(word), 'abcdefghijklmnopqrstuvwxyzäöüß') > 0) cycle
            call terms_of_word(trim(word), language_number(language), terms)
            if (terms%text(1) (:terms%n(1)) == trim(stem)) cycle
            wrong = wrong + 1
            if (wrong < 10) print '(4a)', trim(word), ' ', terms%text(1) (:terms%n(1)), ' '//trim(stem)
        end do
        close (words)
        close (stems)
        call test_assert(suite, wrong == 0, 'all words of '//name)
    end subroutine check_file

    function terms_of_text(text, language) result(list)
        !! Every word with its terms: [original: term/place term/place ...]
        character(len=*), intent(in) :: text, language
        character(len=:), allocatable :: list
        type(words_t) :: words
        type(word_t) :: word
        type(terms_t) :: terms
        integer :: j
        list = ''
        do
            call next_word(text, words, word)
            if (word%n == 0) exit
            call terms_of_word(word%text(:word%n), language_number(language), terms)
            list = list//'['//text(word%first:word%last)//':'
            do j = 1, terms%count
                list = list//' '//terms%text(j) (:terms%n(j))//'/'//achar(48 + terms%place(j))
            end do
            list = list//']'
        end do
    end function terms_of_text

    subroutine check(text, language, expected)
        character(len=*), intent(in) :: text, language, expected
        call test_assert_equal_str(suite, expected, terms_of_text(text, language), text)
    end subroutine check

    subroutine check_words()
        call check('Two words.', 'fr', '[Two: two/0][words: words/0]')
        call check('naïve Café ÉCOLE', 'fr', '[naïve: naive/0][Café: cafe/0][ÉCOLE: ecole/0]')
        call check('u'//char(204)//char(136)//'ber Über', 'de', '[u'//char(204)//char(136)//'ber: uber/0][Über: uber/0]')
        call check('Straße STRASSE', 'de', '[Straße: strass/0][STRASSE: strass/0]')
        call check('Müller Mueller', 'de', '[Müller: mull/0][Mueller: mull/0]')
        call check('ﬁnal ＡＢＣ ﬁ', 'fr', '[ﬁnal: final/0][ＡＢＣ: abc/0][ﬁ: fi/0]')
        call check('Ελλάδα Ёлка Йод', 'el', '[Ελλάδα: ελλαδα/0][Ёлка: елка/0][Йод: йод/0]')
        call check('東京都 京 x', 'ja', '[東京: 東京/0][京都: 京都/0][京: 京/0][x: x/0]')
        call check('soft'//char(194)//char(173)//'ware', 'fr', '[soft'//char(194)//char(173)//'ware: software/0]')
        call check("l'homme don't John's", 'fr', "[l'homme: homme/0][don't: dont/0][John's: johns/0]")
        call check("John's don’t", 'en', "[John's: john/0][don’t: dont/0]")
        call check('E-Mail x-ray well-known', 'fr', '[E-Mail: email/0][x-ray: xray/0][well: well/0][known: known/0]')
        ! malformed UTF-8 separates words
        call check('a'//char(255)//'b'//char(195), 'fr', '[a: a/0][b: b/0]')
    end subroutine check_words

    subroutine check_parts()
        type(terms_t) :: terms
        call check('file_read_at __init__', 'fr', '[file_read_at: file_read_at/0 file/0 read/1 at/2][init: init/0]')
        call check('parseHtmlPage HTMLParser', 'fr', &
            '[parseHtmlPage: parsehtmlpage/0 parse/0 html/1 page/2][HTMLParser: htmlparser/0 html/0 parser/1]')
        call check('iPhone C++ C# F#x c+', 'fr', '[iPhone: iphone/0][C++: c++/0][C#: c#/0][F#: f#/0][x: x/0][c: c/0]')
        call check('3.14 1.000 1,000,000 0.123 2.', 'fr', &
            '[3.14: 3.14/0][1.000: 1.000/0 1000/0][1,000,000: 1000000/0][0.123: 0.123/0][2: 2/0]')
        call check('30.12.2026 1.2.3', 'fr', '[30.12.2026: 30.12.2026/0 30/0 12/1 2026/2][1.2.3: 1.2.3/0 1/0 2/1 3/2]')
        call check('Dampfschifffahrt Häuserblöcke', 'de', &
            '[Dampfschifffahrt: dampfschifffahrt/0 dampf/0 schiff/0 fahrt/0][Häuserblöcke: hauserblock/0 haus/0 block/0]')
        call check('Gravitationswellen Schulhaus', 'de', &
            '[Gravitationswellen: gravitationswell/0 gravitation/0 well/0][Schulhaus: schulhaus/0 schul/0 haus/0]')
        call check('Abteilung Computer Präsident wunderbar', 'de', &
            '[Abteilung: abteil/0][Computer: comput/0][Präsident: prasident/0][wunderbar: wunderbar/0]')
        call check('Autos Auto Kameras Kamera kostenlos', 'de', &
            '[Autos: auto/0][Auto: auto/0][Kameras: kamera/0][Kamera: kamera/0][kostenlos: kostenlos/0]')
        call check('Virusangriffe Testergebnis Wohngebiet', 'de', '[Virusangriffe: virusangriff/0 virus/0 angriff/0]'// &
            '[Testergebnis: testergebnis/0 test/0 ergebnis/0][Wohngebiet: wohngebiet/0 wohn/0 gebiet/0]')
        call terms_of_word('file_read_at', 0, terms)
        call test_assert(suite, terms%places == 3, 'a name takes a place for each part')
        call test_assert(suite, all(terms%kind(:4) == [WHOLE, PART, PART, PART]), 'kinds of terms')
        call terms_of_word(repeat('a_', 32), 0, terms)
        call test_assert(suite, terms%count > 1 .and. terms%count <= TERMS_MAX, 'name with many parts')
    end subroutine check_parts

    subroutine check_languages()
        call test_assert(suite, guess_language('The cat is on the roof of the house and it was there for a day.') == &
            language_number('en'), 'English')
        call test_assert(suite, guess_language('Die Katze ist auf dem Dach des Hauses und sie war dort für einen Tag.') == &
            language_number('de'), 'German')
        call test_assert(suite, guess_language('Le chat est sur le toit de la maison et il y est depuis un jour.') == &
            OTHER_LANGUAGE, 'French')
        call test_assert(suite, language_name(language_number('DE-at')) == 'de', 'name with a region')
        call test_assert(suite, language_number('deu') == OTHER_LANGUAGE, 'three letters')
        call test_assert(suite, language_number('') == OTHER_LANGUAGE .and. language_number('1x') == OTHER_LANGUAGE, 'no name')
    end subroutine check_languages

end program test_analysis
