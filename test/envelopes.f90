! Compares envelopes with those of test/format.py: d below is the SHA-256 of eight of them, one after another. Then every kind of
! change has to be noticed.
program test_envelopes
  use, intrinsic :: iso_fortran_env, only: int64
  use hashes, only: hash_state, start_hash, add_to_hash, end_hash
  use envelopes, only: envelope, seal_envelope, open_header, open_block, stored_size, block_of, size_of_block, first_of_block, &
                       kind_pack, kind_index
  use checks, only: check, note
  implicit none
  integer, parameter :: sizes(8) = [0, 1, 65391, 65392, 65393, 130912, 130913, 300000]
  character(len=1) :: key(32), salt(32), content(300000), stored(331776)
  type(hash_state) :: h
  character(len=64) :: digits
  integer :: i, n
  do i = 1, 32
    key(i) = achar(i - 1)
  end do
  do i = 1, size(content)
    content(i) = achar(content_at(i - 1))
  end do
  call start_hash(h)
  do n = 1, 8
    call compare(sizes(n))
  end do
  call end_hash(h, digits)
  call check(digits == '0230008f6f89a7a81c12b68468da5ebf66022158fae958bd21a0bcd086b68c63', 'bytes of the envelopes')
  call note('envelopes are right')

contains

  function content_at(i) result(r)
    integer, intent(in) :: i
    integer :: r
    r = mod(i*13 + i/1000, 256)
  end function content_at

  subroutine compare(length)
    integer, intent(in) :: length
    type(envelope) :: e, again
    integer :: i, b, at, first, n
    logical :: is_valid
    do i = 1, 32
      salt(i) = achar(mod(length + i - 1, 256))
    end do
    call seal_envelope(e, key, kind_pack, salt, content(1:length), length, stored)
    call add_to_hash(h, stored(1:stored_size(length)))
    call open_header(again, key, kind_index, stored(1:128), is_valid)
    call check(.not. is_valid, 'another kind is refused')
    key(32) = achar(0)
    call open_header(again, key, kind_pack, stored(1:128), is_valid)
    call check(.not. is_valid, 'another key is refused')
    key(32) = achar(31)
    call open_header(again, key, kind_pack, stored(1:128), is_valid)
    call check(is_valid, 'header is accepted')
    call check(again%size == length, 'size')
    do b = 0, block_of(max(0, length - 1))
      at = max(128, 65536*b)
      first = first_of_block(b)
      n = size_of_block(again, b)
      call open_block(again, b + 1, stored(at + 1:at + n + 16), is_valid)
      call check(.not. is_valid, 'an exchanged block is refused')
      call open_block(again, b, stored(at + 1:at + n + 16), is_valid)
      call check(is_valid, 'block is accepted')
      do i = 1, n
        call check(ichar(stored(at + i)) == content_at(first + i - 1), 'opened content')
      end do
    end do
  end subroutine compare
end program test_envelopes
