module fortsearch_cache
    !! A limited part of index files on a local disk, in blocks of fixed size,
    !! above a store that is far away. Files that it knows never change.
    !!
    !!     call cache_open(cache, 'folder/blocks', most_bytes, status)
    !!     call cache_add(cache, name, file_bytes)                 ! each index file
    !!     reader%cache => cache;  reader%distant => my_store
    !!     call search(indexes, question, reader, answer, status)
    !!
    !! What is not here is asked for in one call of `distant%read`. Each
    !! thread has its own reader, the cache is for all.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_parallel, only: lock_t, lock_take, lock_give
    use fortstd_status, only: status_t, status_fail, STD_ERR_NOT_FOUND, STD_ERR_ARGUMENT
    use fortstd_system, only: file_t, file_open, file_close, file_read_into, file_write_from, file_lock, file_sync, &
        OPEN_READ_WRITE, CREATE_IF_MISSING
    use fortsearch_slot_table, only: table_load, table_save, table_remove
    use fortsearch_slots
    use fortsearch_storage, only: block_reader_t, range_t
    implicit none
    private
    public :: cache_open, cache_close, cache_add, cache_remove, cache_pin

    integer(int64), parameter :: PIN_STEP = 1024 * BLOCK_BYTES     ! that is fetched at once

    type, public :: cache_t
        private
        type(lock_t) :: lock                         ! of the slots, never held while bytes are moved
        type(slots_t) :: slots
        type(file_t) :: file
        character(len=:), allocatable :: path
    end type cache_t

    type, extends(block_reader_t), public :: cached_reader_t
        type(cache_t), pointer :: cache => null()
        class(block_reader_t), pointer :: distant => null()
        ! Since the program set them to 0:
        integer :: distant_rounds = 0, distant_ranges = 0
        integer(int64) :: distant_bytes = 0
    contains
        procedure :: read => cached_read
    end type cached_reader_t

    type :: piece_t
        !! The part of a range in one block.
        integer :: range = 0, file = 0
        integer(int32) :: slot = 0, version = 0
        integer(int64) :: serial = 0, block = 0
        integer(int64) :: whole = 0                  ! bytes of the block
        integer(int64) :: first = 0, length = 0      ! in the block
        integer(int64) :: place = 0                  ! in the answer
        integer(int64) :: fetched = 0                ! where the block is among those that were fetched
        logical :: is_first = .false.                ! of the pieces for which this block was fetched
    end type piece_t

contains

    subroutine cache_open(cache, path, most_bytes, status)
        !! Goes on with what `cache_close` left there. After a crash it is empty.
        type(cache_t), intent(out) :: cache
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: most_bytes
        type(status_t), intent(out) :: status
        integer(int64) :: slots
        slots = most_bytes / BLOCK_BYTES
        if (slots < 1 .or. slots > huge(0_int32) / 8) then
            status = status_fail(STD_ERR_ARGUMENT, 'size of the cache')
            return
        end if
        cache%path = path
        call file_open(cache%file, path, OPEN_READ_WRITE, status, creation=CREATE_IF_MISSING)
        if (status%ok()) call file_lock(cache%file, status, wait=.false.)        ! two programs would write over each other
        if (.not. status%ok()) return
        call table_load(path, int(slots), cache%slots)
        call table_remove(path, status)              ! from now on it is wrong
    end subroutine cache_open

    subroutine cache_close(cache, status)
        type(cache_t), intent(inout) :: cache
        type(status_t), intent(out) :: status
        type(status_t) :: closing
        call file_sync(cache%file, status)
        if (status%ok()) call table_save(cache%path, cache%slots, status)
        call file_close(cache%file, closing)
        if (status%ok()) status = closing
    end subroutine cache_close

    subroutine cache_add(cache, name, bytes)
        !! The file has so many bytes. Nothing happens if it is known already.
        type(cache_t), intent(inout) :: cache
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: bytes
        call lock_take(cache%lock)
        call slots_add(cache%slots, name, bytes)
        call lock_give(cache%lock)
    end subroutine cache_add

    subroutine cache_remove(cache, name)
        !! Nobody asks for this file any more. Its name may come again.
        type(cache_t), intent(inout) :: cache
        character(len=*), intent(in) :: name
        call lock_take(cache%lock)
        call slots_remove(cache%slots, name)
        call lock_give(cache%lock)
    end subroutine cache_remove

    subroutine cache_pin(reader, range, status)
        !! These bytes come here and stay. The status is STD_ERR_ARGUMENT if
        !! less than a quarter of the cache would be left for all others.
        type(cached_reader_t), intent(inout) :: reader
        type(range_t), intent(in) :: range
        type(status_t), intent(out) :: status
        type(range_t) :: step(1)
        integer(int8), allocatable, target :: bytes(:)
        integer(int64) :: done
        logical :: is_room
        associate (slots => reader%cache%slots)
            call lock_take(reader%cache%lock)
            is_room = slots%pinned + range%length / BLOCK_BYTES + 2 <= size(slots%slot) / 4 * 3_int64
            call lock_give(reader%cache%lock)
        end associate
        if (.not. is_room) then
            status = status_fail(STD_ERR_ARGUMENT, 'no room to pin so much')
            return
        end if
        allocate (bytes(min(range%length, PIN_STEP)))
        done = 0
        do while (done < range%length)
            step(1) = range_t(range%file, range%first + done, min(PIN_STEP, range%length - done), 0)
            call read_through(reader, step, bytes, .true., status)
            if (.not. status%ok()) return
            done = done + step(1)%length
        end do
    end subroutine cache_pin

    subroutine cached_read(self, ranges, bytes, status)
        class(cached_reader_t), intent(inout) :: self
        type(range_t), intent(in) :: ranges(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        type(status_t), intent(out) :: status
        call read_through(self, ranges, bytes, .false., status)
    end subroutine cached_read

    subroutine read_through(self, ranges, bytes, shall_stay, status)
        class(cached_reader_t), intent(inout) :: self
        type(range_t), intent(in) :: ranges(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        logical, intent(in) :: shall_stay
        type(status_t), intent(out) :: status
        type(piece_t), allocatable :: pieces(:)
        type(range_t), allocatable :: wanted(:)
        integer(int8), allocatable, target :: fetched(:)
        integer(int64) :: n
        integer :: k
        call find_pieces(self%cache, ranges, pieces, status)
        if (.not. status%ok()) return
        call read_here(self%cache, pieces, bytes)
        call want_blocks(ranges, pieces, wanted)
        if (size(wanted) > 0) then
            n = sum(wanted%length)
            allocate (fetched(n))
            call self%distant%read(wanted, fetched, status)
            if (.not. status%ok()) return
            self%distant_rounds = self%distant_rounds + 1
            self%distant_ranges = self%distant_ranges + size(wanted)
            self%distant_bytes = self%distant_bytes + n
            do k = 1, size(pieces)
                associate (p => pieces(k))
                    if (p%slot > 0) cycle
                    bytes(p%place + 1:p%place + p%length) = fetched(p%fetched + p%first + 1:p%fetched + p%first + p%length)
                end associate
            end do
            call keep_blocks(self%cache, pieces, fetched)
        end if
        if (shall_stay) call pin_pieces(self%cache, pieces)
    end subroutine read_through

    subroutine find_pieces(cache, ranges, pieces, status)
        type(cache_t), intent(inout) :: cache
        type(range_t), intent(in) :: ranges(:)
        type(piece_t), allocatable, intent(out) :: pieces(:)
        type(status_t), intent(out) :: status
        integer(int64) :: block, first, behind
        integer :: k, n, f
        n = 0
        do k = 1, size(ranges)
            if (ranges(k)%length > 0) n = n + int((ranges(k)%first + ranges(k)%length - 1) / BLOCK_BYTES &
                - ranges(k)%first / BLOCK_BYTES) + 1
        end do
        allocate (pieces(n))
        n = 0
        call lock_take(cache%lock)
        do k = 1, size(ranges)
            if (ranges(k)%length <= 0) cycle
            f = slots_file(cache%slots, ranges(k)%file)
            behind = ranges(k)%first + ranges(k)%length
            if (f > 0) then
                if (ranges(k)%first < 0 .or. behind > cache%slots%file(f)%bytes) f = 0
            end if
            if (f == 0) then
                status = status_fail(STD_ERR_NOT_FOUND, 'the cache knows no such part of the index file '//trim(ranges(k)%file))
                exit
            end if
            do block = ranges(k)%first / BLOCK_BYTES, (behind - 1) / BLOCK_BYTES
                n = n + 1
                associate (p => pieces(n))
                    first = max(ranges(k)%first, block * BLOCK_BYTES)
                    p = piece_t(k, f, slot_of(cache%slots, f, block), 0, cache%slots%file(f)%serial, block, &
                        min(cache%slots%file(f)%bytes, (block + 1) * BLOCK_BYTES) - block * BLOCK_BYTES, &
                        first - block * BLOCK_BYTES, min(behind, (block + 1) * BLOCK_BYTES) - first, &
                        ranges(k)%place + first - ranges(k)%first)
                    if (p%slot == 0) cycle
                    p%version = cache%slots%slot(p%slot)%version
                    call slot_use(cache%slots, p%slot)
                end associate
            end do
        end do
        call lock_give(cache%lock)
    end subroutine find_pieces

    subroutine read_here(cache, pieces, bytes)
        !! From the slots. Those that got other bytes meanwhile, or that the
        !! disk does not give, have slot 0 afterwards.
        type(cache_t), intent(inout) :: cache
        type(piece_t), intent(inout) :: pieces(:)
        integer(int8), intent(inout), contiguous, target :: bytes(:)
        type(status_t) :: status
        integer(int64) :: got, length
        integer :: k, last
        last = 0
        do while (last < size(pieces))
            k = last + 1
            last = k
            length = pieces(k)%length
            if (pieces(k)%slot == 0) cycle
            do while (last < size(pieces))                 ! as long as they lie side by side here and in the answer
                if (.not. follows(pieces(last), pieces(last + 1))) exit
                last = last + 1
                length = length + pieces(last)%length
            end do
            call file_read_into(cache%file, (pieces(k)%slot - 1) * BLOCK_BYTES + pieces(k)%first, &
                c_loc(bytes(pieces(k)%place + 1)), length, got, status)
            if (.not. status%ok() .or. got < length) call check_slots(cache, pieces(k:last), .false.)
        end do
        call check_slots(cache, pieces, .true.)
    end subroutine read_here

    pure logical function follows(a, b)
        type(piece_t), intent(in) :: a, b
        follows = b%slot == a%slot + 1 .and. b%first == 0 .and. a%first + a%length == BLOCK_BYTES .and. &
            b%place == a%place + a%length
    end function follows

    subroutine check_slots(cache, pieces, is_read)
        !! The slots that could not be read lose what they have.
        type(cache_t), intent(inout) :: cache
        type(piece_t), intent(inout) :: pieces(:)
        logical, intent(in) :: is_read
        integer :: k
        call lock_take(cache%lock)
        do k = 1, size(pieces)
            associate (p => pieces(k))
                if (p%slot == 0) cycle
                if (cache%slots%slot(p%slot)%version == p%version) then
                    if (is_read) cycle
                    call slot_drop(cache%slots, p%slot)
                end if
                p%slot = 0
            end associate
        end do
        call lock_give(cache%lock)
    end subroutine check_slots

    subroutine want_blocks(ranges, pieces, wanted)
        !! The whole blocks of the pieces that are not here, in few ranges.
        type(range_t), intent(in) :: ranges(:)
        type(piece_t), intent(inout) :: pieces(:)
        type(range_t), allocatable, intent(out) :: wanted(:)
        type(range_t), allocatable :: w(:)
        integer(int64) :: next, place
        integer :: k, n, file
        allocate (w(count(pieces%slot == 0)))
        n = 0
        file = 0
        next = 0                                           ! block behind those of the last range
        place = 0
        do k = 1, size(pieces)
            associate (p => pieces(k))
                if (p%slot > 0) cycle
                if (p%file /= file .or. (p%block /= next .and. p%block /= next - 1)) then
                    n = n + 1
                    w(n) = range_t(ranges(p%range)%file, p%block * BLOCK_BYTES, 0, place)
                    file = p%file
                    next = p%block
                end if
                p%is_first = p%block == next
                if (p%is_first) then
                    next = next + 1
                    p%fetched = place
                    place = place + p%whole
                    w(n)%length = w(n)%length + p%whole
                else
                    p%fetched = place - p%whole
                end if
            end associate
        end do
        wanted = w(:n)
    end subroutine want_blocks

    subroutine keep_blocks(cache, pieces, fetched)
        !! A block that cannot be written is fetched again next time.
        type(cache_t), intent(inout) :: cache
        type(piece_t), intent(in) :: pieces(:)
        integer(int8), intent(in), contiguous, target :: fetched(:)
        type(status_t) :: status
        integer(int32) :: slot
        integer :: k
        do k = 1, size(pieces)
            associate (p => pieces(k))
                if (.not. p%is_first) cycle
                call lock_take(cache%lock)
                call slot_take(cache%slots, slot)
                call lock_give(cache%lock)
                if (slot == 0) return
                call file_write_from(cache%file, (slot - 1) * BLOCK_BYTES, c_loc(fetched(p%fetched + 1)), p%whole, status)
                call lock_take(cache%lock)
                if (status%ok()) call slot_fill(cache%slots, slot, p%file, p%serial, p%block)
                if (.not. status%ok()) call slot_drop(cache%slots, slot)
                call lock_give(cache%lock)
            end associate
        end do
    end subroutine keep_blocks

    subroutine pin_pieces(cache, pieces)
        type(cache_t), intent(inout) :: cache
        type(piece_t), intent(in) :: pieces(:)
        integer(int32) :: slot
        integer :: k
        call lock_take(cache%lock)
        do k = 1, size(pieces)
            associate (p => pieces(k))
                if (cache%slots%file(p%file)%serial /= p%serial) cycle
                slot = slot_of(cache%slots, p%file, p%block)
                if (slot > 0) call slot_pin(cache%slots, slot)
            end associate
        end do
        call lock_give(cache%lock)
    end subroutine pin_pieces

end module fortsearch_cache
