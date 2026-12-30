module fortsearch_dictionary
    !! Sorted texts with numbers that rise from one to the next. Groups of 16:
    !! the first one complete, of the others only what differs from the one before.
    !!
    !! Bytes: count, number of groups, a number above all others, place of each
    !! group behind the places (8 bytes each), then the groups.
    use iso_fortran_env, only: int8, int64
    use fortsearch_bytes, only: bytes_t, add_byte, add_bytes, add_text, add_number, add_long, read_number, long_at
    implicit none
    private
    public :: dictionary_add, dictionary_finish, dictionary_open, dictionary_find, dictionary_first, dictionary_next

    integer, parameter :: GROUP = 16
    integer, parameter, public :: KEY_MAX = 255

    type, public :: dictionary_writer_t
        type(bytes_t) :: places, groups
        character(len=KEY_MAX) :: key = ''
        integer :: n = 0                          ! bytes of the last key
        integer(int64) :: count = 0, value = 0
    end type dictionary_writer_t

    type, public :: dictionary_t
        integer(int64) :: count = 0, groups = 0, end_value = 0
        integer(int64) :: places = 0, first = 0, last = 0    ! in the bytes
    end type dictionary_t

    type, public :: entry_t
        !! An entry and where the next one stands.
        character(len=KEY_MAX) :: key = ''
        integer :: n = 0
        integer(int64) :: number = 0              ! from 1, 0 if there is none
        integer(int64) :: value = 0, place = 0
    end type entry_t

contains

    subroutine dictionary_add(w, key, value)
        !! Keys and values must rise.
        type(dictionary_writer_t), intent(inout) :: w
        character(len=*), intent(in) :: key
        integer(int64), intent(in) :: value
        integer :: shared
        if (mod(w%count, int(GROUP, int64)) == 0) then
            call add_long(w%places, w%groups%n)
            shared = 0
            call add_byte(w%groups, len(key))
            call add_text(w%groups, key)
            call add_number(w%groups, value)
        else
            shared = common_length(w%key(:w%n), key)
            call add_byte(w%groups, shared)
            call add_byte(w%groups, len(key) - shared)
            call add_text(w%groups, key(shared + 1:))
            call add_number(w%groups, value - w%value)
        end if
        w%key(:len(key)) = key
        w%n = len(key)
        w%value = value
        w%count = w%count + 1
    end subroutine dictionary_add

    pure integer function common_length(a, b) result(n)
        character(len=*), intent(in) :: a, b
        do n = 0, min(len(a), len(b)) - 1
            if (a(n + 1:n + 1) /= b(n + 1:n + 1)) return
        end do
    end function common_length

    subroutine dictionary_finish(w, end_value, a)
        !! Adds the dictionary to the bytes.
        type(dictionary_writer_t), intent(inout) :: w
        integer(int64), intent(in) :: end_value
        type(bytes_t), intent(inout) :: a
        call add_long(a, w%count)
        call add_long(a, w%places%n / 8)
        call add_long(a, end_value)
        if (w%count == 0) return
        call add_bytes(a, w%places%b(:w%places%n))
        call add_bytes(a, w%groups%b(:w%groups%n))
    end subroutine dictionary_finish

    pure subroutine dictionary_open(b, first, last, d, ok)
        !! The dictionary in the bytes first + 1 to last.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: first, last
        type(dictionary_t), intent(out) :: d
        logical, intent(out) :: ok
        ok = .false.
        if (first < 0 .or. last > size(b, kind=int64) .or. last - first < 24) return
        d%count = long_at(b, first)
        d%groups = long_at(b, first + 8)
        d%end_value = long_at(b, first + 16)
        d%places = first + 24
        d%last = last
        if (d%count < 0 .or. d%groups < 0 .or. d%groups > (last - first) / 8) return
        if (d%groups /= (d%count + GROUP - 1) / GROUP) return
        d%first = d%places + 8 * d%groups
        ok = d%first <= last
    end subroutine dictionary_open

    pure integer(int64) function group_place(b, d, number)
        integer(int8), intent(in), contiguous :: b(:)
        type(dictionary_t), intent(in) :: d
        integer(int64), intent(in) :: number      ! of the group, from 1
        integer(int64) :: place
        place = long_at(b, d%places + 8 * (number - 1))
        group_place = d%last
        if (place >= 0 .and. place < d%last - d%first) group_place = d%first + place
    end function group_place

    pure subroutine dictionary_find(b, d, key, entry, next_value)
        !! The last entry that is not behind `key`, with number 0 if there is
        !! none, and the value of the one after it.
        integer(int8), intent(in), contiguous :: b(:)
        type(dictionary_t), intent(in) :: d
        character(len=*), intent(in) :: key
        type(entry_t), intent(out) :: entry
        integer(int64), intent(out) :: next_value
        type(entry_t) :: next
        integer(int64) :: low, high, middle
        logical :: ok
        next_value = d%end_value
        low = 0
        high = d%groups + 1
        do while (high - low > 1)
            middle = (low + high) / 2
            if (starts_behind(b, d, middle, key)) then
                high = middle
            else
                low = middle
            end if
        end do
        if (low == 0) then
            call dictionary_first(b, d, next, ok)
            if (ok) next_value = next%value
            return
        end if
        next%number = GROUP * (low - 1)
        do
            call dictionary_next(b, d, next, ok)
            if (.not. ok) return
            if (is_behind(next%key(:next%n), key)) exit
            entry = next
        end do
        next_value = next%value
    end subroutine dictionary_find

    pure logical function starts_behind(b, d, number, key)
        !! Whether the first key of the group is behind `key`.
        integer(int8), intent(in), contiguous :: b(:)
        type(dictionary_t), intent(in) :: d
        integer(int64), intent(in) :: number
        character(len=*), intent(in) :: key
        integer(int64) :: place
        integer :: k, n, c
        place = group_place(b, d, number)
        starts_behind = .true.
        if (place >= d%last) return
        n = iand(int(b(place + 1)), 255)
        if (place + 1 + n > d%last) return
        do k = 1, min(n, len(key))
            c = iand(int(b(place + 1 + k)), 255)
            if (c == ichar(key(k:k))) cycle
            starts_behind = c > ichar(key(k:k))
            return
        end do
        starts_behind = n > len(key)
    end function starts_behind

    pure logical function is_behind(a, b)
        !! By bytes, a text before its continuations.
        character(len=*), intent(in) :: a, b
        integer :: k
        do k = 1, min(len(a), len(b))
            if (a(k:k) == b(k:k)) cycle
            is_behind = ichar(a(k:k)) > ichar(b(k:k))
            return
        end do
        is_behind = len(a) > len(b)
    end function is_behind

    pure subroutine dictionary_first(b, d, entry, ok)
        integer(int8), intent(in), contiguous :: b(:)
        type(dictionary_t), intent(in) :: d
        type(entry_t), intent(out) :: entry
        logical, intent(out) :: ok
        call dictionary_next(b, d, entry, ok)
    end subroutine dictionary_first

    pure subroutine dictionary_next(b, d, entry, ok)
        !! The entry behind this one. `ok` is false behind the last one.
        integer(int8), intent(in), contiguous :: b(:)
        type(dictionary_t), intent(in) :: d
        type(entry_t), intent(inout) :: entry
        logical, intent(out) :: ok
        integer(int64) :: place, more
        integer :: shared, n, k
        ok = .false.
        if (entry%number >= d%count) return
        place = entry%place
        shared = 0
        if (mod(entry%number, int(GROUP, int64)) == 0) then
            place = group_place(b, d, entry%number / GROUP + 1)
            entry%value = 0
        else
            if (place >= d%last) return
            shared = iand(int(b(place + 1)), 255)
            place = place + 1
        end if
        if (place >= d%last .or. shared > entry%n) return
        n = iand(int(b(place + 1)), 255)
        place = place + 1
        if (place + n > d%last .or. shared + n > KEY_MAX) return
        do k = 1, n
            entry%key(shared + k:shared + k) = char(iand(int(b(place + k)), 255))
        end do
        entry%n = shared + n
        place = place + n
        call read_number(b, place, more)
        if (more < 0) return
        entry%value = entry%value + more
        entry%place = place
        entry%number = entry%number + 1
        ok = .true.
    end subroutine dictionary_next

end module fortsearch_dictionary
