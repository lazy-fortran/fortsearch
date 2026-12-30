module fortsearch_language
    !! English or German, by the most frequent words. Everything else is not told apart.
    use fortsearch_terms, only: language_number, OTHER_LANGUAGE
    use fortsearch_words, only: words_t, word_t, next_word
    implicit none
    private
    public :: guess_language

    integer, parameter :: WORDS_READ = 400
    character(len=*), parameter :: ENGLISH = ' the of and to is that for it with as are this be on by from or have an not '// &
        'you which can at your if has but we their will was use all when '
    character(len=*), parameter :: GERMAN = ' der die und das den von zu mit sich des ist im dem nicht ein eine als auch '// &
        'es auf für werden aus er hat dass sie nach wird bei einer um am sind noch wie einem über einen so zum oder '

contains

    pure integer function guess_language(text) result(language)
        character(len=*), intent(in) :: text
        type(words_t) :: words
        type(word_t) :: word
        integer :: k, english_words, german_words, n
        english_words = 0
        german_words = 0
        n = 0
        do k = 1, WORDS_READ
            call next_word(text, words, word)
            if (word%n == 0) exit
            n = n + 1
            if (index(ENGLISH, ' '//word%text(:word%n)//' ') > 0) english_words = english_words + 1
            if (index(GERMAN, ' '//word%text(:word%n)//' ') > 0) german_words = german_words + 1
        end do
        language = OTHER_LANGUAGE
        ! In English and German text these are about a third of all words.
        if (8 * max(english_words, german_words) < n .or. english_words == german_words) return
        language = language_number(merge('en', 'de', english_words > german_words))
    end function guess_language

end module fortsearch_language
