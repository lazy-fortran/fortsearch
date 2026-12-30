module fortsearch_lists
    !! The pages of a term. If there are many, they are written in layers by
    !! falling impact, each with its pages by rising number (Ding, Suel 2011,
    !! section 7.1). A layer has about 16 times as many pages as
    !! the one above it. So the best pages of a frequent term lie side by
    !! side, and few layers have to be looked at to learn about a page.
    !!
    !! In the part of the file that stays local: number of pages, place of the
    !! first block, how many pages have which impact, number of pages in each
    !! layer, and for each block its last page, length and largest impact.
    use iso_fortran_env, only: int8, int32, int64, real64
    use fortsearch_bytes, only: bytes_t, add_byte, add_bytes, add_number, read_number
    use fortsearch_packing, only: pack_numbers, unpack_numbers, PACK_MAX
    use fortsearch_postings, only: postings_t, write_pages, BLOCK_MAX
    use fortsearch_scoring, only: IMPACT_LEVELS
    use fortsearch_short, only: LONG_LIST
    implicit none
    private
    public :: class_of, list_clear, list_expect, list_add, list_finish, blocks_read

    integer, parameter, public :: LAYERS = 6
    integer, parameter, public :: CLASSES = 32              ! of impacts
    integer, parameter :: RATIO = 16                        ! of the sizes of two layers
    integer, parameter :: ROWS = 3

    type :: layer_t
        type(bytes_t) :: blocks, table
        type(postings_t) :: open                            ! block
        integer(int32) :: best = 0                          ! impact in it
        integer(int32) :: last = -1
        integer(int64) :: count = 0
        integer :: waiting = 0                              ! blocks not in the table yet
        integer(int32) :: row(PACK_MAX, ROWS) = 0
    end type layer_t

    type, public :: list_writer_t
        !! Takes the pages of one term after the other.
        integer(int64) :: count = 0                         ! pages
        type(bytes_t) :: blocks, table                      ! what `list_finish` gives
        logical :: is_good = .true.                         ! the pages came by rising number
        integer(int32), private :: before = -1
        real(real64), private :: expected(0:CLASSES - 1) = 0         ! pages by class
        integer(int64), private :: class_count(0:CLASSES - 1) = 0
        integer, private :: layers = 0, layer_of(0:CLASSES - 1) = 1
        integer(int32) :: page(LONG_LIST), impact(LONG_LIST)         ! as long as there are few
        type(layer_t), private :: layer(LAYERS)
    end type list_writer_t

    type, public :: blocks_t
        !! The blocks of a long list, read from the table. Those of layer l
        !! are the ones from begin(l) to begin(l + 1) - 1.
        integer(int64) :: pages = 0
        integer :: n = 0
        integer :: begin(LAYERS + 1) = 1
        integer(int32) :: least(LAYERS) = 0                 ! every page of the layer has at least this impact
        real(real64) :: class_count(0:CLASSES - 1) = 0      ! about so many pages have an impact of the class
        integer(int32), allocatable :: first(:), last(:)     ! no page is before `first`
        integer(int32), allocatable :: length(:), best(:), count(:)      ! `count`: pages in the block
        integer(int64), allocatable :: place(:)
    end type blocks_t

contains

    subroutine list_clear(w)
        type(list_writer_t), intent(inout) :: w
        integer :: l
        w%blocks%n = 0
        w%table%n = 0
        w%expected = 0
        if (w%count >= LONG_LIST) then
            w%class_count = 0
            do l = 1, LAYERS
                associate (layer => w%layer(l))
                    layer%blocks%n = 0
                    layer%table%n = 0
                    layer%open%n = 0
                    layer%best = 0
                    layer%last = -1
                    layer%count = 0
                    layer%waiting = 0
                end associate
            end do
        end if
        w%count = 0
        w%before = -1
    end subroutine list_clear

    pure integer function class_of(impact)
        integer(int32), intent(in) :: impact
        class_of = impact * CLASSES / (IMPACT_LEVELS + 1)
    end function class_of

    pure subroutine list_expect(w, class_count)
        !! About so many pages of each class will come. Without a call the
        !! first pages tell how large the layers become.
        type(list_writer_t), intent(inout) :: w
        real(real64), intent(in) :: class_count(0:)
        w%expected = w%expected + class_count
    end subroutine list_expect

    subroutine list_add(w, page, impact)
        type(list_writer_t), intent(inout) :: w
        integer(int32), intent(in) :: page, impact
        integer :: k
        w%is_good = w%is_good .and. page > w%before
        if (.not. w%is_good) return
        w%before = page
        k = int(mod(w%count, int(LONG_LIST, int64))) + 1
        w%page(k) = page
        w%impact(k) = impact
        w%count = w%count + 1
        if (k == LONG_LIST) call spread(w, k)
    end subroutine list_add

    subroutine spread(w, n)
        !! From the first `n` places into the layers.
        type(list_writer_t), intent(inout) :: w
        integer, intent(in) :: n
        integer :: class, k
        do k = 1, n
            class = class_of(w%impact(k))
            w%class_count(class) = w%class_count(class) + 1
        end do
        if (w%count == LONG_LIST) call choose_layers(w)
        do k = 1, n
            call add_to_layer(w%layer(w%layer_of(class_of(w%impact(k)))), w%page(k), w%impact(k))
        end do
    end subroutine spread

    pure subroutine choose_layers(w)
        !! Each layer gets the highest classes, as long as they have at most
        !! 1/16 of the pages of the next one, but fill a block.
        type(list_writer_t), intent(inout) :: w
        real(real64) :: above(0:CLASSES), total          ! pages in this class and those above it
        integer :: lowest(LAYERS), c, l
        if (sum(w%expected) < LONG_LIST) w%expected = real(w%class_count, real64)
        above(CLASSES) = 0
        do c = CLASSES - 1, 0, -1
            above(c) = above(c + 1) + w%expected(c)
        end do
        w%layers = 1
        lowest(1) = 0
        total = above(0)
        do while (w%layers < LAYERS)
            do c = lowest(w%layers) + 1, CLASSES
                if (above(c) * RATIO <= total) exit
            end do
            if (c > CLASSES) exit
            if (above(c) < BLOCK_MAX) exit
            w%layers = w%layers + 1
            lowest(w%layers) = c
            total = above(c)
        end do
        w%layer_of = w%layers
        do l = 1, w%layers                                ! the highest classes become layer 1
            w%layer_of(lowest(l):) = w%layers + 1 - l
        end do
    end subroutine choose_layers

    subroutine add_to_layer(layer, page, impact)
        type(layer_t), intent(inout) :: layer
        integer(int32), intent(in) :: page, impact
        integer :: n
        n = layer%open%n + 1
        layer%open%n = n
        layer%open%page(n) = page
        layer%open%impact(n) = impact
        layer%best = max(layer%best, impact)
        if (n == BLOCK_MAX) call close_block(layer)
    end subroutine add_to_layer

    subroutine close_block(layer)
        type(layer_t), intent(inout) :: layer
        integer(int64) :: before
        integer(int32) :: last
        integer :: n, k
        n = layer%open%n
        if (n > 0) then
            before = layer%blocks%n
            call write_pages(layer%blocks, layer%open, layer%last)
            last = layer%open%page(n)
            k = layer%waiting + 1
            layer%row(k, :) = [last - layer%last - n, int(layer%blocks%n - before, int32), &
                IMPACT_LEVELS - layer%best]
            layer%waiting = k
            layer%last = last
            layer%count = layer%count + n
            layer%open%n = 0
            layer%best = 0
        end if
        if (layer%waiting == 0 .or. (layer%waiting < PACK_MAX .and. n == BLOCK_MAX)) return
        do k = 1, ROWS
            call pack_numbers(layer%table, layer%row(:, k), layer%waiting)
        end do
        layer%waiting = 0
    end subroutine close_block

    subroutine list_finish(w, place)
        !! For a long list. `w%blocks` has the blocks, which the caller writes
        !! to `place`, and `w%table` what stays local.
        type(list_writer_t), intent(inout) :: w
        integer(int64), intent(in) :: place
        integer :: l, c
        call spread(w, int(mod(w%count, int(LONG_LIST, int64))))
        call add_number(w%table, w%count)
        call add_number(w%table, place)
        do c = 0, CLASSES - 1
            call add_byte(w%table, nint(8 * log(1 + real(w%class_count(c), real64)) / log(2.0_real64)))
        end do
        call add_byte(w%table, w%layers)
        do l = 1, w%layers
            if (w%layer(l)%open%n > 0) call close_block(w%layer(l))
            if (w%layer(l)%waiting > 0) call close_block(w%layer(l))
            call add_byte(w%table, findloc(w%layer_of, l, dim=1) - 1)
            call add_number(w%table, w%layer(l)%count)
        end do
        do l = 1, w%layers
            associate (layer => w%layer(l))
                if (layer%count == 0) cycle
                call add_bytes(w%table, layer%table%b(:layer%table%n))
                call add_bytes(w%blocks, layer%blocks%b(:layer%blocks%n))
            end associate
        end do
    end subroutine list_finish

    ! --- reading ------------------------------------------------------------------

    subroutine blocks_read(b, first, last, pages, blocks, ok)
        !! The table in the bytes first + 1 to last of a file with `pages` pages.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(in) :: first, last, pages
        type(blocks_t), intent(inout) :: blocks
        logical, intent(out) :: ok
        integer(int64) :: place, next, count(LAYERS)
        integer :: l, n
        ok = .false.
        place = first
        if (first < 0 .or. last > size(b, kind=int64)) return
        call read_number(b(:last), place, blocks%pages)
        call read_number(b(:last), place, next)
        if (blocks%pages < LONG_LIST .or. blocks%pages > pages .or. next < 0 .or. place + CLASSES >= last) return
        blocks%class_count = 2.0_real64**(iand(int(b(place + 1:place + CLASSES)), 255) / 8.0_real64) - 1
        place = place + CLASSES + 1
        n = b(place)
        if (n < 1 .or. n > LAYERS) return
        count = 0
        do l = 1, n
            if (place >= last) return
            blocks%least(l) = b(place + 1) * ((IMPACT_LEVELS + 1) / CLASSES)
            place = place + 1
            call read_number(b(:last), place, count(l))
        end do
        if (any(blocks%least(:n) < 0) .or. any(count < 0 .or. count > pages) .or. sum(count) /= blocks%pages) return
        blocks%begin(1) = 1
        do l = 1, LAYERS
            blocks%begin(l + 1) = blocks%begin(l) + int((count(l) + BLOCK_MAX - 1) / BLOCK_MAX)
        end do
        blocks%n = blocks%begin(LAYERS + 1) - 1
        ! Each group of rows has at least 6 bytes.
        if (int(blocks%n, int64) > (last - place + 1) * PACK_MAX) return
        call make_room(blocks, blocks%n)
        do l = 1, LAYERS
            call read_layer(b(:last), place, next, blocks%begin(l), blocks%begin(l + 1) - 1, count(l), pages, blocks, ok)
            if (.not. ok) return
        end do
    end subroutine blocks_read

    subroutine read_layer(b, place, next, first, last, count, pages, blocks, ok)
        !! The blocks first to last. `next` is the place of the next one in the file.
        integer(int8), intent(in), contiguous :: b(:)
        integer(int64), intent(inout) :: place, next
        integer, intent(in) :: first, last
        integer(int64), intent(in) :: count, pages
        type(blocks_t), intent(inout) :: blocks
        logical, intent(out) :: ok
        integer(int32) :: row(PACK_MAX, ROWS)
        integer(int64) :: page
        integer :: k, j, r
        ok = .true.
        page = -1
        do k = first, last, PACK_MAX
            r = min(PACK_MAX, last - k + 1)
            do j = 1, ROWS
                call unpack_numbers(b, place, row(:, j), r, ok)
                if (.not. ok) return
            end do
            do j = 1, r
                blocks%count(k + j - 1) = BLOCK_MAX
                if (k + j - 1 == last) blocks%count(last) = int(count - int(last - first, int64) * BLOCK_MAX, int32)
                blocks%first(k + j - 1) = int(page + 1, int32)
                page = page + row(j, 1) + blocks%count(k + j - 1)
                ok = page < pages .and. row(j, 3) <= IMPACT_LEVELS
                if (.not. ok) return
                blocks%last(k + j - 1) = int(page, int32)
                blocks%place(k + j - 1) = next
                blocks%length(k + j - 1) = row(j, 2)
                blocks%best(k + j - 1) = IMPACT_LEVELS - row(j, 3)
                next = next + row(j, 2)
            end do
        end do
    end subroutine read_layer

    subroutine make_room(blocks, n)
        type(blocks_t), intent(inout) :: blocks
        integer, intent(in) :: n
        if (allocated(blocks%last)) then
            if (size(blocks%last) >= n) return
            deallocate (blocks%first, blocks%last, blocks%length, blocks%best, blocks%count, blocks%place)
        end if
        allocate (blocks%first(n), blocks%last(n), blocks%length(n), blocks%best(n), blocks%count(n), blocks%place(n))
    end subroutine make_room

end module fortsearch_lists
