module fortsearch_slot_table
    !! What lies in the slots, in a file next to them while no program uses
    !! them: a mark, the bytes of a block, the number of slots and that of
    !! files. For each file its name and bytes, for each slot its file, its
    !! block and whether it is pinned, and a sum that tells damage.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int32, int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_open, file_close, file_read_into, file_write_from, file_info, file_info_t, &
        file_sync, file_remove, file_exists, OPEN_READ, OPEN_WRITE, CREATE_OR_EMPTY
    use fortsearch_slots
    use fortsearch_storage, only: NAME_MAX
    implicit none
    private
    public :: table_load, table_save, table_remove

    integer(int64), parameter :: MARK = 7310585481234567001_int64
    integer, parameter :: HEAD = 4, NAME_LONGS = NAME_MAX / 8

contains

    subroutine table_save(path, slots, status)
        character(len=*), intent(in) :: path
        type(slots_t), intent(in) :: slots
        type(status_t), intent(out) :: status
        integer(int64), allocatable, target :: a(:)
        type(file_t) :: file
        type(status_t) :: closing
        integer :: k, at, number(0:size(slots%file)), files
        files = count(slots%file%name /= '')
        allocate (a(HEAD + files * (NAME_LONGS + 1) + size(slots%slot) + 1))
        a(:HEAD) = [MARK, BLOCK_BYTES, size(slots%slot, kind=int64), int(files, int64)]
        number = 0
        at = HEAD
        do k = 1, size(slots%file)
            if (slots%file(k)%name == '') cycle
            number(k) = maxval(number) + 1
            a(at + 1:at + NAME_LONGS) = transfer(slots%file(k)%name, a)
            a(at + NAME_LONGS + 1) = slots%file(k)%bytes
            at = at + NAME_LONGS + 1
        end do
        do k = 1, size(slots%slot)
            associate (s => slots%slot(k))
                a(at + k) = shiftl(int(number(s%file), int64), 32) + 2_int64 * s%block + merge(1, 0, slot_is_pinned(slots, k))
            end associate
        end do
        a(size(a)) = check_sum(a(:size(a) - 1))
        call file_open(file, name_of(path), OPEN_WRITE, status, creation=CREATE_OR_EMPTY)
        if (.not. status%ok()) return
        call file_write_from(file, 0_int64, c_loc(a), 8 * size(a, kind=int64), status)
        if (status%ok()) call file_sync(file, status)
        call file_close(file, closing)
    end subroutine table_save

    subroutine table_load(path, count, slots)
        !! Nothing is in the slots if there is no table or one that does not fit.
        character(len=*), intent(in) :: path
        integer, intent(in) :: count
        type(slots_t), intent(out) :: slots
        integer(int64), allocatable, target :: a(:)
        logical :: ok
        call slots_open(slots, count)
        call read_table(name_of(path), a, ok)
        if (ok) ok = size(a) > HEAD
        if (ok) ok = all(a(:3) == [MARK, BLOCK_BYTES, int(count, int64)]) .and. &
            a(size(a)) == check_sum(a(:size(a) - 1)) .and. a(HEAD) >= 0 .and. a(HEAD) < size(a)
        if (ok) ok = size(a) == HEAD + a(HEAD) * (NAME_LONGS + 1) + count + 1
        if (.not. ok) return
        call take_table(a, slots, ok)
        if (.not. ok) call slots_open(slots, count)
    end subroutine table_load

    subroutine take_table(a, slots, ok)
        integer(int64), intent(in) :: a(:)
        type(slots_t), intent(inout) :: slots
        logical, intent(out) :: ok
        character(len=NAME_MAX) :: name
        integer(int64) :: block
        integer(int32) :: k
        integer :: at, f
        at = HEAD
        ok = .true.
        do f = 1, int(a(HEAD))
            name = transfer(a(at + 1:at + NAME_LONGS), name)
            at = at + NAME_LONGS + 1
            ok = a(at) >= 0 .and. a(at) / BLOCK_BYTES < huge(0_int32) .and. name /= ''
            if (ok) ok = slots_file(slots, name) == 0
            if (.not. ok) return
            call slots_add(slots, name, a(at))
        end do
        do k = 1, size(slots%slot)
            f = int(shiftr(a(at + k), 32))
            block = iand(shiftr(a(at + k), 1), int(huge(0_int32), int64))
            if (f == 0) cycle
            ok = f > 0 .and. f <= size(slots%file)
            if (ok) ok = block < size(slots%file(f)%slot)
            if (ok) ok = slot_of(slots, f, block) == 0
            if (.not. ok) return
            call slot_fill(slots, k, f, slots%file(f)%serial, block)
            if (btest(a(at + k), 0)) call slot_pin(slots, k)
        end do
    end subroutine take_table

    subroutine read_table(name, a, ok)
        character(len=*), intent(in) :: name
        integer(int64), allocatable, target, intent(out) :: a(:)
        logical, intent(out) :: ok
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        integer(int64) :: got
        ok = .false.
        call file_open(file, name, OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        if (status%ok()) then
            allocate (a(info%size / 8))
            call file_read_into(file, 0_int64, c_loc(a), 8 * size(a, kind=int64), got, status)
            ok = status%ok() .and. got == info%size
        end if
        call file_close(file, status)
    end subroutine read_table

    subroutine table_remove(path, status)
        character(len=*), intent(in) :: path
        type(status_t), intent(out) :: status
        if (file_exists(name_of(path))) call file_remove(name_of(path), status)
    end subroutine table_remove

    pure integer(int64) function check_sum(a) result(sum)
        integer(int64), intent(in) :: a(:)
        integer(int64) :: k
        sum = 0
        do k = 1, size(a, kind=int64)
            sum = ieor(ishftc(sum, 7), a(k))
        end do
    end function check_sum

    pure function name_of(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name
        name = path//'.table'
    end function name_of

end module fortsearch_slot_table
