! Reads of values for a program with many threads that take most of their time without the lock of the program. With the lock:
! find_parcel. Then without it: open_parcel, which reads the disk, opens and expands. Meanwhile something else may have come to the
! place, or the block has gone to the bucket. The hash of the value tells, and then read_value has to do it with the lock.
! Who reads each value only once calls load_parcels for those that open_parcel did not find on this computer, and opens them again
module free_reads
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, get_hash, are_equal, copy_part
  use blocks, only: domain_key
  use compression, only: expand_with, expanding
  use envelopes, only: envelope, block_size, header_size, tag_size, unit, kind_pack, block_of, first_of_block, &
                       stored_size, open_header, open_block
  use far_reads, only: far_bytes, load_far, copy_far
  use frames, only: frame_head, frame_size, largest_frame
  use packs, only: p
  use store_disk, only: read_here
  use values, only: value_place, find_value, read_record, kind_bytes
  implicit none
  private
  public :: parcel, parcel_opener, find_parcel, open_parcel, load_parcels

  integer, parameter :: usual_blocks = 2             ! a frame of texts has about 4 KiB, wherever it begins

  type :: parcel                       ! where a value stands
    private
    character(len=1) :: hash(32)
    integer(int64) :: address = 0      ! of its pack
    integer :: pack_size = 0, frame = 0, position = 0, size = 0
    integer :: behind = 0              ! the end of its frame, once the head has told it
    character(len=1), allocatable :: bytes(:)        ! the value, if it has no pack yet
  end type parcel

  type :: parcel_opener                ! memory for one thread. Each parcel after another may use it
    private
    character(len=1), allocatable :: stored(:), part(:), records(:)
    type(expanding) :: work
    type(far_bytes) :: far
  end type parcel_opener

contains

  subroutine find_parcel(hash, x, is_done)           ! not done: there is none, it cannot be found now, or it stands in pieces
    character(len=1), intent(in) :: hash(:)
    type(parcel), intent(out) :: x
    logical, intent(out) :: is_done
    type(value_place) :: place
    call find_value(hash, place, is_done)
    is_done = is_done .and. place%kind == kind_bytes
    if (.not. is_done) return
    x%hash = hash(1:32)
    x%size = place%size
    if (place%pack == 0) then
      allocate (x%bytes(place%size))
      call read_record(place, 0, x%bytes, is_done)
      return
    end if
    x%address = p(place%pack)%address
    x%pack_size = p(place%pack)%size
    x%frame = place%frame
    x%position = place%position
  end subroutine find_parcel

  subroutine open_parcel(x, o, bytes, is_done)       ! bytes: as many as the value has
    type(parcel), intent(inout) :: x
    type(parcel_opener), intent(inout) :: o
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    integer :: records, length, first, behind
    is_done = size(bytes) == x%size
    if (.not. is_done) return
    if (allocated(x%bytes)) then
      bytes = x%bytes
      return
    end if
    behind = min(x%pack_size, first_of_block(block_of(x%frame) + usual_blocks))
    if (x%behind > 0) behind = x%behind
    call read_part(x, o, behind, is_done)
    if (.not. is_done) return
    first = x%frame - first_of_block(block_of(x%frame))
    is_done = first + frame_head <= size(o%part)
    if (.not. is_done) return
    records = int(iand(number_at(o%part, first + 1), 4294967295_int64))
    length = int(ishft(number_at(o%part, first + 1), -32))
    first = first + frame_head
    is_done = records >= 0 .and. records <= largest_frame .and. x%position + x%size <= records &
      .and. length >= 0 .and. length <= records .and. length <= x%pack_size - x%frame - frame_head
    if (.not. is_done) return
    x%behind = x%frame + frame_head + length
    if (first + length > size(o%part)) call read_part(x, o, x%behind, is_done)
    if (.not. is_done) return
    if (length == records) then
      call copy_part(o%part, first + x%position + 1, bytes, 1, x%size)
    else
      if (allocated(o%records)) then
        if (size(o%records) < records) deallocate (o%records)
      end if
      if (.not. allocated(o%records)) allocate (o%records(max(records, 4*frame_size)))
      call expand_with(o%work, o%part(first + 1:first + length), o%records(1:records), is_done, least=int(x%position + x%size, int64))
      if (.not. is_done) return
      call copy_part(o%records, x%position + 1, bytes, 1, x%size)
    end if
    call get_hash(bytes, hash)
    is_done = are_equal(hash, x%hash)
  end subroutine open_parcel

  subroutine load_parcels(x, is_wanted, is_patient, o)           ! their frames, as far as they are known. A long one may need a second time
    type(parcel), intent(in) :: x(:)
    logical, intent(in) :: is_wanted(:), is_patient  ! as in objects
    type(parcel_opener), intent(inout) :: o
    integer(int64) :: at(2*size(x)), length(2*size(x))
    integer :: i, n, behind, first, bytes
    n = 0
    do i = 1, size(x)
      if (.not. is_wanted(i) .or. allocated(x(i)%bytes) .or. x(i)%pack_size == 0) cycle
      if (any(domain_key /= achar(0))) then
        n = n + 1
        at(n) = x(i)%address
        length(n) = unit
      end if
      behind = x(i)%behind
      if (behind == 0) behind = min(x(i)%pack_size, first_of_block(block_of(x(i)%frame) + usual_blocks))
      call place_in_pack(x(i), behind, first, bytes)
      n = n + 1
      at(n) = x(i)%address + first
      length(n) = bytes
    end do
    call load_far(o%far, at(:n), length(:n), is_patient)
  end subroutine load_parcels

  subroutine place_in_pack(x, behind, first, bytes)  ! of the whole blocks from its frame to this place in the content
    type(parcel), intent(in) :: x
    integer, intent(in) :: behind
    integer, intent(out) :: first, bytes
    first = block_of(x%frame)*block_size
    bytes = min((block_of(behind - 1) + 1)*block_size, stored_size(x%pack_size)) - first
  end subroutine place_in_pack

  subroutine read_stored(far, at, bytes, is_done)
    type(far_bytes), intent(in) :: far
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    call copy_far(far, at, bytes, is_done)
    if (.not. is_done) call read_here(at, bytes, is_done)
  end subroutine read_stored

  subroutine read_part(x, o, behind, is_done)        ! content of the pack from the block with the frame on, into part
    type(parcel), intent(in) :: x
    type(parcel_opener), intent(inout) :: o
    integer, intent(in) :: behind      ! place in the content
    logical, intent(out) :: is_done
    type(envelope) :: e
    character(len=1) :: head(unit)
    integer :: b, first, last, at, n, place
    logical :: is_sealed
    first = block_of(x%frame)
    last = block_of(behind - 1)
    call place_in_pack(x, behind, place, n)
    if (allocated(o%stored)) deallocate (o%stored, o%part)
    allocate (o%stored(n), o%part(min(x%pack_size, first_of_block(last + 1)) - first_of_block(first)))
    is_sealed = any(domain_key /= achar(0))
    is_done = .true.
    if (is_sealed) call read_stored(o%far, x%address, head, is_done)
    if (is_done .and. is_sealed) call open_header(e, domain_key, kind_pack, head(1:header_size), is_done)
    if (is_done .and. is_sealed) is_done = e%size == x%pack_size
    if (is_done) call read_stored(o%far, x%address + place, o%stored, is_done)
    do b = first, last
      if (.not. is_done) return
      at = (b - first)*block_size
      if (b == 0) at = header_size
      n = min(x%pack_size, first_of_block(b + 1)) - first_of_block(b)
      if (is_sealed) call open_block(e, b, o%stored(at + 1:at + n + tag_size), is_done)      ! without a key the hash is enough
      call copy_part(o%stored, at + 1, o%part, first_of_block(b) - first_of_block(first) + 1, n)
    end do
  end subroutine read_part
end module free_reads
