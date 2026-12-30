program test_search
    !! Answers from index files against scores of all pages, whichever blocks
    !! are local, from several files and from one merged file.
    use fortsearch, only: index_t
    use checked_files
    use layered_store
    use made_pages
    implicit none
    type(made_t), allocatable :: pages(:)
    type(layered_t), allocatable :: store, joined
    type(index_t), allocatable :: indexes(:), one(:)
    integer, parameter :: BEGIN(4) = [1, 4200, 4301, 4501]

    call checks_begin('search')
    allocate (pages(4500), store, joined)
    call make_pages(pages)
    call build_files(pages, store, BEGIN, indexes)
    call check_answers('files', pages, store, indexes, BEGIN, 40)
    call merge_into(store, indexes, joined, one)
    call check_answers('merged file', pages, joined, one, [1, 4501], 20)
    call close_all(indexes)
    call close_all(one)
    call checks_end()

end program test_search
