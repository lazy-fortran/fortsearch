program fortsearch_tool
    !! Builds, merges, describes and asks index files.
    use iso_fortran_env, only: int64, real64, error_unit
    use fortsearch
    use fortsearch_bytes, only: read_number
    use fortsearch_dictionary, only: dictionary_next, entry_t
    use fortsearch_index, only: index_frame
    use fortsearch_layout, only: length_of_block
    use fortstd_status, only: status_t
    use fortstd_system, only: time_steady
    use page_files
    implicit none
    character(len=:), allocatable :: command
    call argument(1, command)
    select case (command)
    case ('build')
        call build()
    case ('merge')
        call merge_files()
    case ('sizes')
        call sizes()
    case ('ask')
        call ask()
    case ('measure')
        call measure()
    case default
        print '(a)', 'usage: fortsearch COMMAND', &
            '  build INDEX PAGES...       one line for each page: address, title, headings, language,', &
            '                             seconds since 1970 and text, with tabs between', &
            '  merge INDEX INDEXES...', &
            '  sizes INDEXES...           bytes of the local part and of the blocks', &
            '  ask QUESTION INDEXES...    word +word -word "a phrase" site: lang: after: before:', &
            '  measure QUESTIONS HITS REPEAT INDEXES...    a file with a question in each line'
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

    subroutine build()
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
        call builder_open(builder, sink)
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
        character(len=16), parameter :: NAMES(10) = [character(len=16) :: 'field lengths', 'time', 'language', &
            'site of a page', 'names of sites', 'first of frame', 'place of frame', 'common terms', 'tables of blocks', &
            'first rare terms']
        integer(int64) :: pages, top, blocks, texts, first, behind, place, length, lists, rare
        logical :: ok
        integer :: k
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
        do k = 1, size(indexes)
            call index_frame(indexes(k), indexes(k)%pages - 1, place, length, first, behind, ok)
            if (ok) texts = texts + place + length
        end do
        print '(a, t20, i14, f10.3, a)', '  texts', texts, real(texts, real64) / pages, ' bytes per page'
        call list_bytes(indexes, lists, rare)
        print '(a, t20, i14, f10.3, a)', '  lists of pages', lists, real(lists, real64) / pages, ' bytes per page'
        print '(a, t20, i14, f10.3, a)', '  rare terms', rare, real(rare, real64) / pages, ' bytes per page'
        print '(a, t20, i14, f10.3, a)', '  positions', blocks - texts - lists - rare, &
            real(blocks - texts - lists - rare, real64) / pages, ' bytes per page'
        print '(a, t20, i14)', 'pages', sum(indexes%pages)
        print '(a, t20, i14)', 'common terms', sum(indexes%common%count)
        print '(a, t20, i14)', 'blocks of rare', sum(indexes%sparse%count)
    end subroutine sizes

    subroutine list_bytes(indexes, lists, rare)
        !! Bytes of the lists of common terms without positions, and of the
        !! blocks of rare terms with theirs.
        type(index_t), intent(in) :: indexes(:)
        integer(int64), intent(out) :: lists, rare
        type(entry_t), allocatable :: common, sparse
        integer(int64) :: place, number
        integer :: f, k
        logical :: found
        lists = 0
        rare = 0
        do f = 1, size(indexes)
            allocate (common, sparse)
            do
                call dictionary_next(indexes(f)%top, indexes(f)%common, common, found)
                if (.not. found) exit
                place = indexes(f)%tables + common%value
                do k = 1, 3
                    call read_number(indexes(f)%top, place, number)
                end do
                lists = lists + number
            end do
            do
                call dictionary_next(indexes(f)%top, indexes(f)%sparse, sparse, found)
                if (.not. found) exit
                rare = rare + length_of_block(sparse%value)
            end do
            deallocate (common, sparse)
        end do
    end subroutine list_bytes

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
        !! For each question its fastest time in microseconds, what was read,
        !! and the hits as address=score. EAGER in the environment sets eager_bytes.
        type(file_reader_t) :: reader
        type(index_t), allocatable :: indexes(:)
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        character(len=:), allocatable :: name, digits
        character(len=1000) :: line
        integer(int64) :: begin, best
        integer :: unit, io, hits, repeat, k
        integer(int64) :: eager
        eager = 2097152
        call get_environment_variable('EAGER', line, status=io)
        if (io == 0) read (line, *) eager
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
            do k = 1, repeat
                begin = time_steady()
                call search(indexes, question, reader, answer, status, hits=hits, eager_bytes=eager)
                call check(status)
                best = min(best, time_steady() - begin)
            end do
            write (*, '(a, 5(a, i0))', advance='no') trim(line), achar(9), best / 1000, achar(9), answer%rounds, achar(9), &
                answer%requests, achar(9), answer%bytes, achar(9), answer%blocks
            do k = 1, size(answer%hits)
                write (*, '(3a, f0.5)', advance='no') achar(9), answer%hits(k)%address, '=', answer%hits(k)%score
            end do
            print '(a)', ''
        end do
    end subroutine measure

end program fortsearch_tool
