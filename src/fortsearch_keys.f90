module fortsearch_keys
    !! A term is known in an index file by 48 bits of a hash. Ten million terms
    !! in a file make an unknown word look like one of them once in 28 million
    !! questions, and web pages have several terms each that are nowhere else.
    use iso_fortran_env, only: int64
    use fortsearch_hash, only: hash_of
    implicit none
    private
    public :: key_of, key_number, key_text

    integer, parameter, public :: KEY_BYTES = 6

contains

    pure character(len=KEY_BYTES) function key_of(term)
        character(len=*), intent(in) :: term
        integer(int64) :: h
        h = hash_of(term)
        key_of = key_text(ieor(shiftr(h, 48), iand(h, maskr(48, int64))))
    end function key_of

    pure character(len=KEY_BYTES) function key_text(number)
        !! The highest byte comes first, so that keys and numbers have the same order.
        integer(int64), intent(in) :: number
        integer :: k
        do k = 1, KEY_BYTES
            key_text(k:k) = char(int(ibits(number, 8 * (KEY_BYTES - k), 8)))
        end do
    end function key_text

    pure integer(int64) function key_number(key) result(number)
        character(len=KEY_BYTES), intent(in) :: key
        integer :: k
        number = 0
        do k = 1, KEY_BYTES
            number = 256 * number + ichar(key(k:k))
        end do
    end function key_number

end module fortsearch_keys
