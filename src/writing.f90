! Writing envelopes, and what went wrong. After trouble nothing is written any more until the store is opened again.
module writing
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk, write_disk, flush_disk, random_bytes, give_back
  use byte_numbers, only: get_hash, copy_part
  use envelopes, only: envelope, seal_envelope, stored_size
  use regions, only: take_place
  use blocks, only: domain_key, forget_place
  implicit none
  private
  public :: trouble, trouble_disk, trouble_full, trouble_damage, open_writing, write_envelope, wait_for_disk, hash_envelope, &
            change_number

  integer, parameter :: trouble_disk = 1, trouble_full = 2, trouble_damage = 3
  integer, parameter :: large = 262144 ! bytes that are worth giving back
  integer :: trouble = 0
  integer(int64) :: change_number = 0  ! of the last change, see store.f90
  character(len=1), allocatable :: stored(:)         ! an envelope as the disk gets it

contains

  subroutine open_writing(largest)     ! content of an envelope
    integer, intent(in) :: largest
    trouble = 0
    if (.not. allocated(stored)) allocate (stored(stored_size(largest)))
  end subroutine open_writing

  ! Address -1: at the next place of the goal, see regions.f90
  subroutine write_envelope(goal, kind, bytes, address, hash, check)
    integer, intent(in) :: goal, kind
    character(len=1), intent(in) :: bytes(:)
    integer(int64), intent(inout) :: address
    character(len=1), intent(inout) :: hash(:), check(:)
    character(len=1) :: salt(32)
    type(envelope) :: e
    integer :: length
    logical :: is_done
    length = stored_size(size(bytes))
    if (trouble /= 0) return
    if (address == -1) call take_place(goal, length, address)
    if (address == -1) trouble = trouble_full
    if (trouble /= 0) return
    call random_bytes(salt)
    call seal_envelope(e, domain_key, kind, salt, bytes, size(bytes), stored)
    call copy_part(e%header, 65, check, 1, 32)
    call get_hash(stored(1:length), hash)
    call forget_place(address, length)
    call write_disk(address, stored(1:length), is_done)
    if (.not. is_done) trouble = trouble_disk
    if (length > large) call give_back(stored)
  end subroutine write_envelope

  subroutine wait_for_disk()           ! until what was written before survives a power cut
    logical :: is_done
    if (trouble /= 0) return
    call flush_disk(is_done)
    if (.not. is_done) trouble = trouble_disk
  end subroutine wait_for_disk

  subroutine hash_envelope(address, length, hash, is_done)       ! of one that was found. Its content has length bytes
    integer(int64), intent(in) :: address
    integer, intent(in) :: length
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    call read_disk(address, stored(1:stored_size(length)), is_done)
    if (is_done) call get_hash(stored(1:stored_size(length)), hash)
  end subroutine hash_envelope
end module writing
