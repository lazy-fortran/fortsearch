module fortsearch_slots
    !! Which blocks of which files lie in the slots of a local file, and which
    !! one goes when a new block needs room: the hand walks over the slots and
    !! takes the first one that was not used since it came by, where each of
    !! up to three uses protects for one pass. Pinned blocks stay.
    use iso_fortran_env, only: int8, int32, int64
    use fortsearch_storage, only: NAME_MAX
    implicit none
    private
    public :: slots_open, slots_file, slots_add, slots_remove, slot_of, slot_use, slot_take, slot_fill, slot_drop, slot_pin, &
        slot_is_pinned

    integer(int64), parameter, public :: BLOCK_BYTES = 4096
    integer(int8), parameter :: USES_MOST = 3, PINNED = 4, IS_FILLED = 5        ! while its bytes are written

    type, public :: slot_file_t
        character(len=NAME_MAX) :: name = ''                 ! empty: another file can take the place
        integer(int64) :: bytes = 0
        integer(int64) :: serial = 0                         ! no other file ever has it
        integer(int32), allocatable :: slot(:)               ! by block, from 0. 0: not here
    end type slot_file_t

    type, public :: slot_t
        integer(int32) :: file = 0, block = 0                ! file 0: nobody's
        integer(int32) :: version = 0                        ! another one, once other bytes may be in it
        integer(int8) :: uses = 0
    end type slot_t

    type, public :: slots_t
        type(slot_file_t), allocatable :: file(:)
        type(slot_t), allocatable :: slot(:)
        integer(int64) :: pinned = 0
        integer(int32) :: hand = 0
        integer(int64) :: serial = 0
    end type slots_t

contains

    subroutine slots_open(s, n)
        type(slots_t), intent(out) :: s
        integer, intent(in) :: n
        allocate (s%file(0), s%slot(n))
    end subroutine slots_open

    pure integer function slots_file(s, name) result(f)
        !! 0 if it is not known.
        type(slots_t), intent(in) :: s
        character(len=*), intent(in) :: name
        do f = size(s%file), 1, -1
            if (s%file(f)%name == name) return
        end do
    end function slots_file

    subroutine slots_add(s, name, bytes)
        type(slots_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: bytes
        integer :: f
        f = slots_file(s, name)
        if (f > 0) then
            if (s%file(f)%bytes == bytes) return
            call slots_remove(s, name)
        end if
        f = slots_file(s, '')
        if (f == 0) then
            call one_more(s)
            f = size(s%file)
        end if
        s%file(f)%name = name
        s%file(f)%bytes = bytes
        s%serial = s%serial + 1
        s%file(f)%serial = s%serial
        allocate (s%file(f)%slot(0:(bytes + BLOCK_BYTES - 1) / BLOCK_BYTES - 1), source=0)
    end subroutine slots_add

    subroutine one_more(s)
        !! Moves the lists of slots, since they are long.
        type(slots_t), intent(inout) :: s
        type(slot_file_t), allocatable :: more(:)
        integer :: f
        allocate (more(size(s%file) + 1))
        do f = 1, size(s%file)
            more(f)%name = s%file(f)%name
            more(f)%bytes = s%file(f)%bytes
            more(f)%serial = s%file(f)%serial
            call move_alloc(s%file(f)%slot, more(f)%slot)
        end do
        call move_alloc(more, s%file)
    end subroutine one_more

    subroutine slots_remove(s, name)
        type(slots_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        integer :: f, b
        f = slots_file(s, name)
        if (f == 0) return
        do b = 0, size(s%file(f)%slot) - 1
            if (s%file(f)%slot(b) > 0) call slot_drop(s, s%file(f)%slot(b))
        end do
        deallocate (s%file(f)%slot)
        s%file(f)%name = ''
        s%file(f)%serial = 0
    end subroutine slots_remove

    pure integer(int32) function slot_of(s, f, block) result(slot)
        type(slots_t), intent(in) :: s
        integer, intent(in) :: f
        integer(int64), intent(in) :: block
        slot = s%file(f)%slot(block)
    end function slot_of

    subroutine slot_use(s, slot)
        type(slots_t), intent(inout) :: s
        integer(int32), intent(in) :: slot
        if (s%slot(slot)%uses < USES_MOST) s%slot(slot)%uses = s%slot(slot)%uses + 1_int8
    end subroutine slot_use

    subroutine slot_take(s, slot)
        !! One for new bytes, 0 if all are pinned. Nobody else takes it before
        !! `slot_fill` or `slot_drop`.
        type(slots_t), intent(inout) :: s
        integer(int32), intent(out) :: slot
        integer(int64) :: step
        do step = 1, (USES_MOST + 1_int64) * size(s%slot)
            s%hand = mod(s%hand, size(s%slot)) + 1
            associate (now => s%slot(s%hand))
                if (now%uses >= PINNED) cycle
                if (now%uses > 0) then
                    now%uses = now%uses - 1_int8
                    cycle
                end if
            end associate
            slot = s%hand
            call slot_drop(s, slot)
            s%slot(slot)%uses = IS_FILLED
            return
        end do
        slot = 0
    end subroutine slot_take

    subroutine slot_fill(s, slot, f, serial, block)
        !! It has the bytes of the block now. Nobody's again if the file went
        !! meanwhile or another thread was faster.
        type(slots_t), intent(inout) :: s
        integer(int32), intent(in) :: slot
        integer, intent(in) :: f
        integer(int64), intent(in) :: serial, block
        s%slot(slot)%uses = 0
        if (s%file(f)%serial /= serial) return
        if (s%file(f)%slot(block) > 0) return
        s%slot(slot)%file = f
        s%slot(slot)%block = int(block, int32)
        s%file(f)%slot(block) = slot
    end subroutine slot_fill

    subroutine slot_drop(s, slot)
        type(slots_t), intent(inout) :: s
        integer(int32), intent(in) :: slot
        associate (now => s%slot(slot))
            if (now%file > 0) s%file(now%file)%slot(now%block) = 0
            if (now%uses == PINNED) s%pinned = s%pinned - 1
            now%file = 0
            now%uses = 0
            now%version = now%version + 1
        end associate
    end subroutine slot_drop

    subroutine slot_pin(s, slot)
        type(slots_t), intent(inout) :: s
        integer(int32), intent(in) :: slot
        if (s%slot(slot)%uses == PINNED) return
        s%slot(slot)%uses = PINNED
        s%pinned = s%pinned + 1
    end subroutine slot_pin

    pure logical function slot_is_pinned(s, slot)
        type(slots_t), intent(in) :: s
        integer, intent(in) :: slot
        slot_is_pinned = s%slot(slot)%uses == PINNED
    end function slot_is_pinned

end module fortsearch_slots
