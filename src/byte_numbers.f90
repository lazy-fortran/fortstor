! Numbers of 8 bytes, the lowest first, and the hash as bytes
module byte_numbers
  use, intrinsic :: iso_fortran_env, only: int64
  use machine_ffi, only: copy_bytes
  use hashes, only: hash_state, start_hash, add_to_hash, end_hash
  implicit none
  private
  public :: number_at, put_number, get_hash, finish_hash, are_equal, order_of, copy_part, clear_part

contains

  function number_at(b, at) result(n)
    character(len=1), intent(in) :: b(:)
    integer, intent(in) :: at          ! place of the first byte, from 1
    integer(int64) :: n
    integer :: i
    n = 0
    do i = at + 7, at, -1
      n = ior(ishft(n, 8), int(ichar(b(i)), int64))
    end do
  end function number_at

  subroutine put_number(b, at, n)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at
    integer(int64), intent(in) :: n
    integer :: i
    do i = 0, 7
      b(at + i) = achar(int(iand(ishft(n, -8*i), 255_int64)))
    end do
  end subroutine put_number

  subroutine finish_hash(h, hash)      ! 32 bytes
    type(hash_state), intent(inout) :: h
    character(len=1), intent(inout) :: hash(:)
    character(len=64) :: digits
    integer :: i, j
    call end_hash(h, digits)
    do i = 0, 7
      do j = 0, 3
        hash(4*i + j + 1) = achar(int(iand(ishft(h%h(i + 1), 8*j - 24), 255_int64)))
      end do
    end do
  end subroutine finish_hash

  subroutine get_hash(bytes, hash)
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: hash(:)
    type(hash_state) :: h
    call start_hash(h)
    if (size(bytes) > 0) call add_to_hash(h, bytes)
    call finish_hash(h, hash)
  end subroutine get_hash

  function are_equal(a, b) result(r)   ! takes the same time wherever they differ
    character(len=1), intent(in) :: a(:), b(:)
    logical :: r
    integer :: i, difference
    difference = 0
    do i = 1, size(a)
      difference = ior(difference, ieor(ichar(a(i)), ichar(b(i))))
    end do
    r = difference == 0
  end function are_equal

  function order_of(a, b) result(r)    ! by their bytes. -1: a comes first, 0: they are equal
    character(len=1), intent(in) :: a(:), b(:)
    integer :: r, i
    do i = 1, min(size(a), size(b))
      if (a(i) == b(i)) cycle
      r = 1
      if (ichar(a(i)) < ichar(b(i))) r = -1
      return
    end do
    r = 0
    if (size(a) < size(b)) r = -1
    if (size(a) > size(b)) r = 1
  end function order_of

  subroutine copy_part(from, first, to, at, count)               ! to(at:) = from(first:), count bytes. They do not overlap
    character(len=1), intent(in) :: from(:)
    character(len=1), intent(inout) :: to(:)
    integer, intent(in) :: first, at, count
    if (count > 0) call copy_bytes(from(first:first + count - 1), to(at:at + count - 1))
  end subroutine copy_part

  subroutine clear_part(b, first, last)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: first, last
    integer :: i
    do i = first, last
      b(i) = achar(0)
    end do
  end subroutine clear_part
end module byte_numbers
