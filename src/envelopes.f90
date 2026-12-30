! Envelopes of the store: a header and content in sealed blocks, see FORMAT.md. Suite 2 is AES-256-GCM. A key of 32 bytes 0 means
! suite 1: everybody can read the content, and its tags only notice damage.
! Sources: FORMAT.md, RFC 5869 (HKDF), RFC 2104 (HMAC).
module envelopes
  use, intrinsic :: iso_fortran_env, only: int64
  use hashes, only: hash_state, start_hash, add_to_hash
  use byte_numbers, only: number_at, put_number, finish_hash, are_equal, copy_part, clear_part
  use gcm, only: gcm_key, start_gcm, seal_bytes, open_bytes
  implicit none
  private
  public :: envelope, block_size, header_size, tag_size, unit, largest_content, seal_envelope, open_header, open_block
  public :: in_first, in_others, block_of, first_of_block, size_of_block, stored_size, authenticate
  public :: format_version, version_digit, kind_pack, kind_index, kind_change, kind_start, kind_key, kind_list, kind_packs

  integer, parameter :: block_size = 8192, header_size = 128, tag_size = 16, unit = 4096
  integer, parameter :: in_others = block_size - tag_size, in_first = in_others - header_size     ! content of a block
  integer, parameter :: largest_content = 67108864/block_size*in_others - header_size              ! fills a region
  integer, parameter :: format_version = 2
  character(len=1), parameter :: version_digit = '2'                                               ! also in mark and info below
  integer, parameter :: kind_pack = 1, kind_index = 2, kind_change = 3, kind_start = 4, kind_key = 5
  integer, parameter :: kind_list = 6, kind_packs = 7

  type :: envelope
    integer :: suite
    integer :: size                    ! of the content
    type(gcm_key) :: k
    character(len=1) :: header(128)    ! bytes 33 to 64 are the salt, 65 to 96 the key check
  end type envelope

contains

  subroutine authenticate(secret, message, code)                 ! HMAC-SHA-256. The secret has at most 64 bytes
    character(len=1), intent(in) :: secret(:), message(:)
    character(len=1), intent(inout) :: code(:)
    character(len=1) :: b(64), inner(32)
    type(hash_state) :: h
    integer :: i, turn, mask
    do turn = 1, 2
      mask = 54
      if (turn == 2) mask = 92
      do i = 1, 64
        b(i) = achar(mask)
        if (i <= size(secret)) b(i) = achar(ieor(mask, ichar(secret(i))))
      end do
      call start_hash(h)
      call add_to_hash(h, b)
      if (turn == 1) call add_to_hash(h, message)
      if (turn == 2) call add_to_hash(h, inner)
      if (turn == 1) call finish_hash(h, inner)
      if (turn == 2) call finish_hash(h, code)
    end do
  end subroutine authenticate

  subroutine take_keys(e, domain_key, check)
    type(envelope), intent(inout) :: e
    character(len=1), intent(in) :: domain_key(:)
    character(len=1), intent(inout) :: check(:)
    character(len=10), parameter :: info = 'fortstor 2'
    character(len=1) :: secret(32), key(32), message(43)
    integer :: i
    e%suite = 1
    do i = 1, 32
      if (domain_key(i) /= achar(0)) e%suite = 2
    end do
    call authenticate(e%header(33:64), domain_key, secret)
    do i = 1, len(info)
      message(32 + i) = info(i:i)
    end do
    message(43) = achar(1)
    call authenticate(secret, message(33:43), key)
    do i = 1, 32
      message(i) = key(i)
    end do
    message(43) = achar(2)
    call authenticate(secret, message, check)
    if (e%suite == 2) call start_gcm(e%k, key)
  end subroutine take_keys

  subroutine make_open_tag(e, b, content, tag)       ! of suite 1
    type(envelope), intent(in) :: e
    integer, intent(in) :: b
    character(len=1), intent(in) :: content(:)
    character(len=1), intent(inout) :: tag(:)
    character(len=1) :: number(8), hash(32)
    type(hash_state) :: h
    call put_number(number, 1, int(b, int64))
    call start_hash(h)
    call add_to_hash(h, e%header)
    call add_to_hash(h, number)
    if (size(content) > 0) call add_to_hash(h, content)
    call finish_hash(h, hash)
    call copy_part(hash, 1, tag, 1, tag_size)
  end subroutine make_open_tag

  ! ------ Places. Blocks and positions count from 0

  function block_of(position) result(b)
    integer, intent(in) :: position
    integer :: b
    b = 0
    if (position >= in_first) b = 1 + (position - in_first)/in_others
  end function block_of

  function first_of_block(b) result(position)
    integer, intent(in) :: b
    integer :: position
    position = 0
    if (b > 0) position = in_first + (b - 1)*in_others
  end function first_of_block

  function size_of_block(e, b) result(r)
    type(envelope), intent(in) :: e
    integer, intent(in) :: b
    integer :: r
    r = in_others
    if (b == 0) r = in_first
    r = min(r, e%size - first_of_block(b))
  end function size_of_block

  function stored_size(content) result(r)            ! of an envelope with so much content
    integer, intent(in) :: content
    integer :: r, b
    b = block_of(max(0, content - 1))
    r = b*block_size + content - first_of_block(b) + tag_size
    if (b == 0) r = r + header_size
    r = (r + unit - 1)/unit*unit
  end function stored_size

  subroutine set_nonce(nonce, b)
    character(len=1), intent(inout) :: nonce(:)
    integer, intent(in) :: b
    call clear_part(nonce, 1, 12)
    call put_number(nonce, 1, int(b, int64))
  end subroutine set_nonce

  ! ------ Writing. The salt is random and used once

  subroutine seal_envelope(e, domain_key, kind, salt, content, length, stored)
    type(envelope), intent(inout) :: e
    character(len=1), intent(in) :: domain_key(:), salt(:), content(:)
    integer, intent(in) :: kind, length
    character(len=1), intent(inout) :: stored(:)
    character(len=8), parameter :: mark = 'fstor 2 '
    character(len=1) :: nonce(12), check(32)
    integer :: i, b, first, now, at
    at = 0
    now = 0
    call clear_part(e%header, 1, 128)
    do i = 1, 7
      e%header(i) = mark(i:i)
    end do
    e%header(8) = achar(10)
    call put_number(e%header, 9, int(kind, int64))
    call put_number(e%header, 25, int(length, int64))
    do i = 1, 32
      e%header(32 + i) = salt(i)
    end do
    call take_keys(e, domain_key, check)
    call put_number(e%header, 17, int(e%suite, int64))
    do i = 1, 32
      e%header(64 + i) = check(i)
    end do
    e%size = length
    do i = 1, 128
      stored(i) = e%header(i)
    end do
    do b = 0, block_of(max(0, length - 1))
      first = first_of_block(b)
      now = size_of_block(e, b)
      at = max(header_size, b*block_size)
      call copy_part(content, first + 1, stored, at + 1, now)
      if (e%suite == 1) then
        call make_open_tag(e, b, stored(at + 1:at + now), stored(at + now + 1:at + now + tag_size))
        cycle
      end if
      call set_nonce(nonce, b)
      call seal_bytes(e%k, nonce, e%header, stored(at + 1:at + now), stored(at + now + 1:at + now + tag_size))
    end do
    call clear_part(stored, at + now + tag_size + 1, stored_size(length))
  end subroutine seal_envelope

  ! ------ Reading

  subroutine open_header(e, domain_key, kind, bytes, is_valid)   ! the first 128 bytes
    type(envelope), intent(inout) :: e
    character(len=1), intent(in) :: domain_key(:), bytes(:)
    integer, intent(in) :: kind
    logical, intent(out) :: is_valid
    character(len=1) :: check(32)
    integer(int64) :: length
    integer :: i
    do i = 1, 128
      e%header(i) = bytes(i)
    end do
    length = number_at(bytes, 25)
    is_valid = bytes(1) == 'f' .and. bytes(7) == version_digit .and. number_at(bytes, 9) == kind .and. length >= 0 &
       .and. length <= largest_content
    if (.not. is_valid) return
    e%size = int(length)
    call take_keys(e, domain_key, check)
    is_valid = are_equal(check, bytes(65:96)) .and. number_at(bytes, 17) == e%suite
  end subroutine open_header

  subroutine open_block(e, b, bytes, is_valid)       ! its content and its tag. The content is then readable
    type(envelope), intent(in) :: e
    integer, intent(in) :: b
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_valid
    character(len=1) :: nonce(12), tag(16), right_tag(16)
    integer :: i, n
    n = size(bytes) - tag_size
    is_valid = n == size_of_block(e, b)
    if (.not. is_valid) return
    do i = 1, tag_size
      tag(i) = bytes(n + i)
    end do
    if (e%suite == 1) then
      call make_open_tag(e, b, bytes(1:n), right_tag)
      is_valid = are_equal(tag, right_tag)
      return
    end if
    call set_nonce(nonce, b)
    call open_bytes(e%k, nonce, e%header, bytes(1:n), tag, is_valid)
  end subroutine open_block
end module envelopes
