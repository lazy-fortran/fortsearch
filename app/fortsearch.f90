program fortsearch_tool
    !! Builds, merges, describes and asks index files.
    use iso_fortran_env, only: int64, real64, error_unit
    use fortsearch
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_frame, index_pairs
    use fortsearch_layout, only: length_of_block
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    use far_files, only: far_reader_t
    use page_files
    implicit none
    character(len=:), allocatable :: command
    call argument(1, command)
    select case (command)
    case ('build')
        call build(.true.)
    case ('build-lists')
        call build(.false.)
    case ('merge')
        call merge_files()
    case ('sizes')
        call sizes()
    case ('ask')
        call ask()
    case ('measure')
        call measure()
    case ('measure-far')
        call measure_far()
    case default
        print '(a)', 'usage: fortsearch COMMAND', &
            '  build INDEX PAGES...       one line for each page: address, title, headings, language,', &
            '                             seconds since 1970 and text, with tabs between', &
            '  build-lists INDEX PAGES... without titles and texts', &
            '  merge INDEX INDEXES...', &
            '  sizes INDEXES...           bytes of the local part and of the blocks', &
            '  ask QUESTION INDEXES...    word +word -word "a phrase" site: lang: after: before:', &
            '  measure QUESTIONS HITS REPEAT INDEXES...    a file with a question in each line', &
            '  measure-far QUESTIONS HITS CACHE BYTES MILLISECONDS INDEXES...    with a cache of so many bytes', &
            '                             above files that need so long for each round'
    end select

contains

    subroutine argument(k, text)
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: text
        integer :: n
        call get_command_argument(k, length=n)
        allocate (character(len=n) :: text)
        call get_command_argument(k, text)
    end subroutine argument

    subroutine check(status)
        type(status_t), intent(in) :: status
        if (status%ok()) return
        write (error_unit, '(a)') status%message
        stop 1
    end subroutine check

    subroutine build(keep_texts)
        logical, intent(in) :: keep_texts
        type(file_sink_t), target :: sink
        type(builder_t), allocatable :: builder
        type(page_file_t) :: file
        type(page_t) :: page
        type(status_t) :: status
        character(len=:), allocatable :: name
        integer :: k
        logical :: found
        call argument(2, name)
        call sink%open(name, status)
        call check(status)
        allocate (builder)
        call builder_open(builder, sink, keep_texts)
        do k = 3, command_argument_count()
            call argument(k, name)
            call pages_open(file, name, status)
            call check(status)
            do
                call pages_next(file, page, found)
                if (.not. found) exit
                call builder_add(builder, page)
            end do
            call pages_close(file)
        end do
        call builder_finish(builder, status)
        call check(status)
        call sink%close(status)
        call check(status)
    end subroutine build

    subroutine open_files(first, reader, indexes)
        !! The index files from argument `first` on.
        integer, intent(in) :: first
        type(file_reader_t), intent(inout) :: reader
        type(index_t), allocatable, intent(out) :: indexes(:)
        type(status_t) :: status
        character(len=:), allocatable :: path
        character(len=20) :: name
        integer :: k
        allocate (indexes(command_argument_count() - first + 1))
        do k = 1, size(indexes)
            call argument(first + k - 1, path)
            write (name, '(i0)') k
            call reader%add(name, path, status)
            call check(status)
            call index_open(indexes(k), reader, name, reader%size_of(name), status)
            call check(status)
        end do
    end subroutine open_files

    subroutine merge_files()
        type(file_reader_t) :: reader
        type(file_sink_t), target :: sink
        type(index_t), allocatable :: indexes(:)
        type(status_t) :: status
        character(len=:), allocatable :: name
        call open_files(3, reader, indexes)
        call argument(2, name)
        call sink%open(name, status)
        call check(status)
        call merge_indexes(indexes, reader, sink, status)
        call check(status)
        call sink%close(status)
        call check(status)
    end subroutine merge_files

    subroutine sizes()
        type(file_reader_t) :: reader
        type(index_t), allocatable :: indexes(:)
        character(len=16), parameter :: NAMES(11) = [character(len=16) :: 'time', 'language', &
            'site of a page', 'names of sites', 'first of frame', 'place of frame', 'long lists', 'tables of blocks', &
            'short lists', 'sizes of pairs', 'places of pairs']
        integer(int64) :: pages, top, blocks, texts, pairs, first, behind, place, length, short
        logical :: ok
        integer :: k, level
        call open_files(2, reader, indexes)
        pages = max(1_int64, sum(indexes%pages))
        blocks = sum(indexes%blocks_bytes)
        top = 0
        do k = 1, size(NAMES)
            print '(a, t20, i14, f10.3, a)', NAMES(k), sum(indexes%section(k + 1) - indexes%section(k)), &
                real(sum(indexes%section(k + 1) - indexes%section(k)), real64) / pages, ' bytes per page'
            top = top + sum(indexes%section(k + 1) - indexes%section(k))
        end do
        print '(a, t20, i14, f10.3, a)', 'local part', top, real(top, real64) / pages, ' bytes per page'
        print '(a, t20, i14, f10.3, a)', 'blocks', blocks, real(blocks, real64) / pages, ' bytes per page'
        texts = 0
        pairs = 0
        do k = 1, size(indexes)
            call index_frame(indexes(k), indexes(k)%pages - 1, place, length, first, behind, ok)
            if (ok) texts = texts + place + length
            if (ok) pairs = pairs - place - length
            call index_pairs(indexes(k), indexes(k)%pages - 1, place, length, level, ok)
            if (ok) pairs = pairs + place + length
        end do
        print '(a, t20, i14, f10.3, a)', '  texts', texts, real(texts, real64) / pages, ' bytes per page'
        print '(a, t20, i14, f10.3, a)', '  pairs', pairs, real(pairs, real64) / pages, ' bytes per page'
        short = short_bytes(indexes)
        print '(a, t20, i14, f10.3, a)', '  long lists', blocks - texts - pairs - short, &
            real(blocks - texts - pairs - short, real64) / pages, ' bytes per page'
        print '(a, t20, i14, f10.3, a)', '  short lists', short, real(short, real64) / pages, ' bytes per page'
        print '(a, t20, i14)', 'pages', sum(indexes%pages)
        print '(a, t20, i14)', 'long lists', sum(indexes%long%count)
        print '(a, t20, i14)', 'blocks of short', sum(indexes%sparse%count)
    end subroutine sizes

    integer(int64) function short_bytes(indexes) result(bytes)
        !! Of the blocks with short lists.
        type(index_t), intent(in) :: indexes(:)
        type(entry_t), allocatable :: entry
        integer :: f
        logical :: found
        bytes = 0
        do f = 1, size(indexes)
            if (allocated(entry)) deallocate (entry)
            allocate (entry)
            do
                call dictionary_next(indexes(f)%top, indexes(f)%sparse, entry, found)
                if (.not. found) exit
                bytes = bytes + length_of_block(entry%value)
            end do
        end do
    end function short_bytes

    subroutine ask()
        type(file_reader_t) :: reader
        type(index_t), allocatable :: indexes(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: k
        call open_files(3, reader, indexes)
        call argument(2, text)
        allocate (question)
        call question_parse(text, question)
        call search(indexes, question, reader, answer, status)
        call check(status)
        do k = 1, size(answer%hits)
            associate (hit => answer%hits(k))
                print '(f8.3, 2x, a)', hit%score, hit%address
                print '(10x, a)', hit%title, hit%passage
            end associate
        end do
        print '(i0, a, i0, a, i0, a)', answer%rounds, ' rounds, ', answer%requests, ' ranges, ', answer%bytes, ' bytes'
    end subroutine ask

    subroutine measure()
        !! For each question its fastest time in microseconds, that without
        !! the texts of the hits, what was read, and the hits as address=score.
        type(file_reader_t) :: reader
        type(index_t), allocatable :: indexes(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        character(len=:), allocatable :: name, digits
        character(len=1000) :: line
        integer(int64) :: begin, best, ranking
        integer :: unit, io, hits, repeat, k
        integer(int64) :: eager
        call eager_wanted(eager)
        call open_files(5, reader, indexes)
        call argument(2, name)
        call argument(3, digits)
        read (digits, *) hits
        call argument(4, digits)
        read (digits, *) repeat
        open (newunit=unit, file=name, status='old', action='read')
        allocate (question)
        do
            read (unit, '(a)', iostat=io) line
            if (io /= 0) exit
            call question_parse(trim(line), question)
            best = huge(best)
            ranking = huge(ranking)
            do k = 1, repeat
                begin = time_steady()
                call search(indexes, question, reader, answer, status, hits=hits, eager_bytes=eager)
                call check(status)
                best = min(best, time_steady() - begin)
                ranking = min(ranking, answer%ranking_time)
            end do
            write (*, '(a, 6(a, i0))', advance='no') trim(line), achar(9), best / 1000, achar(9), ranking / 1000, &
                achar(9), answer%rounds, achar(9), answer%requests, achar(9), answer%bytes, achar(9), answer%blocks
            call print_hits(answer)
        end do
    end subroutine measure

    subroutine eager_wanted(eager)
        !! EAGER in the environment, or as many bytes as `search` takes.
        integer(int64), intent(out) :: eager
        character(len=20) :: digits
        integer :: missing
        eager = USUAL_EAGER
        call get_environment_variable('EAGER', digits, status=missing)
        if (missing == 0) read (digits, *) eager
    end subroutine eager_wanted

    subroutine print_hits(answer)
        type(answer_t), intent(in) :: answer
        integer :: k
        do k = 1, size(answer%hits)
            write (*, '(3a, f0.5)', advance='no') achar(9), answer%hits(k)%address, '=', answer%hits(k)%score
        end do
        print '(a)', ''
    end subroutine print_hits

    subroutine measure_far()
        !! Each question once: its microseconds, the rounds, ranges and bytes
        !! that it needed, those of them that were far, and the hits.
        type(far_reader_t), target :: far
        type(cache_t), target :: cache
        type(cached_reader_t) :: reader
        type(index_t), allocatable :: indexes(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        character(len=:), allocatable :: name, digits
        character(len=1000) :: line
        integer(int64) :: begin, eager
        integer :: unit, io, hits
        call argument(3, digits)
        read (digits, *) hits
        call open_far(far, cache, reader, indexes)
        call eager_wanted(eager)
        call argument(2, name)
        open (newunit=unit, file=name, status='old', action='read')
        allocate (question)
        do
            read (unit, '(a)', iostat=io) line
            if (io /= 0) exit
            call question_parse(trim(line), question)
            reader%distant_rounds = 0
            reader%distant_ranges = 0
            reader%distant_bytes = 0
            begin = time_steady()
            call search(indexes, question, reader, answer, status, hits=hits, eager_bytes=eager)
            call check(status)
            write (*, '(a, 7(a, i0))', advance='no') trim(line), achar(9), (time_steady() - begin) / 1000, &
                achar(9), answer%rounds, achar(9), answer%requests, achar(9), answer%bytes, &
                achar(9), reader%distant_rounds, achar(9), reader%distant_ranges, achar(9), reader%distant_bytes
            call print_hits(answer)
        end do
        call cache_close(cache, status)
        call check(status)
    end subroutine measure_far

    subroutine open_far(far, cache, reader, indexes)
        !! The hot ranges are pinned before the delay begins.
        type(far_reader_t), intent(inout), target :: far
        type(cache_t), intent(inout), target :: cache
        type(cached_reader_t), intent(inout) :: reader
        type(index_t), allocatable, intent(out) :: indexes(:)
        type(range_t), allocatable :: ranges(:)
        type(status_t) :: status
        character(len=:), allocatable :: name, digits
        integer(int64) :: most_bytes, milliseconds
        integer :: f, k
        call argument(4, name)
        call argument(5, digits)
        read (digits, *) most_bytes
        call argument(6, digits)
        read (digits, *) milliseconds
        call cache_open(cache, name, most_bytes, status)
        call check(status)
        call open_files(7, far%files, indexes)
        reader%cache => cache
        reader%distant => far
        do f = 1, size(indexes)
            call cache_add(cache, indexes(f)%name, far%files%size_of(indexes(f)%name))
            call hot_ranges(indexes(f), ranges)
            do k = 1, min(2, size(ranges))
                call cache_pin(reader, ranges(k), status)
                call check(status)
            end do
        end do
        far%delay = milliseconds * 1000000
    end subroutine open_far

end program fortsearch_tool
