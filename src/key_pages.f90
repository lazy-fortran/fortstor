! The key of the store on a bare disk, sealed under a password and under a recovery key. The same page stands twice, behind the two
! start records. Sources: FORMAT.md, RFC 9106 (Argon2).
module key_pages
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk, write_disk, flush_disk, random_bytes, give_back_numbers
  use byte_numbers, only: number_at, put_number, copy_part, clear_part
  use regions, only: region_size
  use envelopes, only: unit
  use gcm, only: gcm_key, start_gcm, seal_bytes, open_bytes
  use argon2, only: derive_key
  implicit none
  private
  public :: write_keys, open_keys, make_recovery_key, clear_keys, memory_blocks, by_password, by_recovery, by_key, &
            without_key, recovery_length

  integer, parameter :: by_password = 1, by_recovery = 2, lock_size = 128, recovery_length = 32
  integer, parameter :: without_key = 4              ! an open store, which everybody can read
  integer, parameter :: by_key = 3     ! the secret is the key itself, from a program that had opened the store
  integer, parameter :: passes = 3, most_passes = 100, most_blocks = 1048576
  integer :: memory_blocks = 65536     ! of 1 KiB for new locks, the second choice of RFC 9106. Tests take less
  integer(int64), allocatable :: memory(:)
  character(len=1) :: page(unit)

contains

  subroutine make_recovery_key(text)   ! 160 random bits
    character(len=1), intent(inout) :: text(:)
    character(len=32), parameter :: letters = '0123456789abcdefghjkmnpqrstvwxyz'
    character(len=1) :: b(recovery_length)
    integer :: i, n
    call random_bytes(b)
    do i = 1, recovery_length
      n = mod(ichar(b(i)), 32) + 1
      text(i) = letters(n:n)
    end do
  end subroutine make_recovery_key

  subroutine take_memory(blocks)
    integer, intent(in) :: blocks
    if (allocated(memory)) then
      if (size(memory) >= 128*blocks + 384) return
      deallocate (memory)
    end if
    allocate (memory(128*blocks + 384))
  end subroutine take_memory

  ! A lock has 128 bytes: kind, passes, blocks, salt (16), nonce (12), 4 bytes 0, and from byte 64 the sealed key and its tag
  subroutine make_lock(kind, secret, length, key, at)            ! behind page(at)
    integer, intent(in) :: kind, length, at
    character(len=1), intent(in) :: secret(:), key(:)
    character(len=1) :: b(28), strong(32), sealed(32), tag(16)
    type(gcm_key) :: k
    call clear_part(page, at + 1, at + lock_size)
    call random_bytes(b)
    call put_number(page, at + 1, int(kind, int64))
    call put_number(page, at + 9, int(passes, int64))
    call put_number(page, at + 17, int(memory_blocks, int64))
    call copy_part(b, 1, page, at + 25, 28)
    call take_memory(memory_blocks)
    call derive_key(secret, length, page(at + 25:at + 40), passes, memory_blocks, memory, strong)
    call give_back_numbers(memory)
    call start_gcm(k, strong)
    call copy_part(key, 1, sealed, 1, 32)
    call seal_bytes(k, page(at + 41:at + 52), page(at + 1:at + 64), sealed, tag)
    call copy_part(sealed, 1, page, at + 65, 32)
    call copy_part(tag, 1, page, at + 97, 16)
  end subroutine make_lock

  subroutine clear_keys(is_done)       ! for an open store
    logical, intent(out) :: is_done
    call clear_part(page, 1, unit)
    call write_disk(int(unit, int64), page, is_done)
    if (is_done) call write_disk(region_size + unit, page, is_done)
    if (is_done) call flush_disk(is_done)
  end subroutine clear_keys

  subroutine write_keys(password, length, recovery, key, is_done)
    character(len=1), intent(in) :: password(:), recovery(:), key(:)
    integer, intent(in) :: length
    logical, intent(out) :: is_done
    character(len=8), parameter :: mark = 'fstkeys1'
    integer :: i
    call clear_part(page, 1, unit)
    do i = 1, 8
      page(i) = mark(i:i)
    end do
    call put_number(page, 9, 2_int64)
    call make_lock(by_password, password, length, key, lock_size)
    call make_lock(by_recovery, recovery, recovery_length, key, 2*lock_size)
    call write_disk(int(unit, int64), page, is_done)             ! one after the other, so that one is always whole
    if (is_done) call flush_disk(is_done)
    if (is_done) call write_disk(region_size + unit, page, is_done)
    if (is_done) call flush_disk(is_done)
  end subroutine write_keys

  subroutine open_keys(kind, secret, length, key, is_valid)      ! not valid: another secret, or no store
    integer, intent(in) :: kind, length
    character(len=1), intent(in) :: secret(:)
    character(len=1), intent(inout) :: key(:)
    logical, intent(out) :: is_valid
    character(len=1) :: strong(32), sealed(32)
    type(gcm_key) :: k
    integer(int64) :: passes_there, blocks_there
    integer :: place, at
    is_valid = kind == by_key .and. length == size(key)
    if (is_valid) call copy_part(secret, 1, key, 1, length)
    if (kind == without_key) call clear_part(key, 1, size(key))
    if (kind == without_key) is_valid = .true.
    if (kind == by_key .or. kind == without_key) return
    do place = 0, 1
      call read_disk(place*region_size + unit, page, is_valid)
      if (is_valid) is_valid = page(1) == 'f' .and. page(4) == 'k' .and. page(8) == '1'
      at = kind*lock_size
      passes_there = number_at(page, at + 9)
      blocks_there = number_at(page, at + 17)
      if (is_valid) is_valid = number_at(page, at + 1) == kind .and. passes_there >= 1 .and. passes_there <= most_passes &
        .and. blocks_there >= 8 .and. blocks_there <= most_blocks .and. mod(blocks_there, 4_int64) == 0
      if (.not. is_valid) cycle
      call take_memory(int(blocks_there))
      call derive_key(secret, length, page(at + 25:at + 40), int(passes_there), int(blocks_there), memory, strong)
      call give_back_numbers(memory)
      call start_gcm(k, strong)
      call copy_part(page, at + 65, sealed, 1, 32)
      call open_bytes(k, page(at + 41:at + 52), page(at + 1:at + 64), sealed, page(at + 97:at + 112), is_valid)
      if (is_valid) call copy_part(sealed, 1, key, 1, 32)
      if (is_valid) return
    end do
  end subroutine open_keys
end module key_pages
