module damaged_files
    !! One good index file in memory, and copies of it with changed bytes.
    use iso_fortran_env, only: int8, int64
    use fortsearch
    use fortsearch_bytes, only: long_at
    use fortstd_status, only: status_t
    use layered_store
    use made_pages
    implicit none
    private
    public :: damaged_begin, damaged_open, damaged_ask

    integer(int8), allocatable :: good(:)
    integer(int64) :: place_of_local          ! the local part is hit in every second change

contains

    subroutine damaged_begin(s, damaged, status)
        !! With an argument: other random numbers, and that many files.
        type(layered_t), intent(inout), target :: s
        integer, intent(inout) :: damaged
        type(status_t), intent(out) :: status
        type(builder_t), allocatable :: builder
        type(made_t), allocatable :: pages(:)
        character(len=20) :: argument
        integer :: k
        call random_init(command_argument_count() == 0, .false.)
        if (command_argument_count() > 0) then
            call get_command_argument(1, argument)
            read (argument, *) damaged
        end if
        allocate (builder, pages(2300), s%file(1))
        call make_pages(pages)
        call builder_open(builder, s%file(1))
        do k = 1, size(pages)
            call builder_add(builder, pages(k)%page)
        end do
        call builder_finish(builder, status)
        good = s%file(1)%bytes(:s%file(1)%n)
        place_of_local = long_at(good, size(good) - FOOTER_BYTES + 8_int64)
    end subroutine damaged_begin

    subroutine damaged_open(s, index, status)
        !! The good file with one to eight changed bytes.
        type(layered_t), intent(inout) :: s
        type(index_t), intent(out) :: index
        type(status_t), intent(out) :: status
        integer(int64) :: place
        integer :: k
        s%file(1)%bytes(:size(good)) = good
        do k = 1, 1 + random_below(8)
            place = 1 + random_below(size(good))
            if (random_below(2) == 0) place = place_of_local + 1 + random_below(int(size(good) - place_of_local))
            s%file(1)%bytes(place) = int(random_below(256) - 128, int8)
        end do
        call index_open(index, s, '1', size(good, kind=int64), status)
    end subroutine damaged_open

    subroutine damaged_ask(s, file, with_phrase, questions)
        type(layered_t), intent(inout) :: s
        type(index_t), intent(in) :: file(1)
        logical, intent(in) :: with_phrase
        integer, intent(in) :: questions
        type(question_t), allocatable :: question
        type(answer_t) :: answer
        type(status_t) :: status
        type(task_t) :: task
        integer :: k
        allocate (question)
        do k = 1, questions
            do
                call make_task(task)
                if (with_phrase .eqv. task%phrase_n > 0) exit
            end do
            call question_parse(task%text, question)
            call search(file, question, s, answer, status)
        end do
    end subroutine damaged_ask

end module damaged_files
