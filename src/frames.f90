! The records of a pack stand in frames of about 8 KiB, which are compressed as a whole, see "Pack" in FORMAT.md. So many small
! values shrink together, and reading one of them reads one frame.
module frames
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part, clear_part
  use compression, only: compress, expand
  use packs, only: p, read_pack
  use blocks, only: read_chunk, keep_chunk, chunk_size
  use store_disk, only: give_back
  implicit none
  private
  public :: frame_size, frame_head, largest_frame, put_frame, read_frame

  integer, parameter :: frame_size = 8192            ! a frame ends with the record that reaches it
  integer, parameter :: frame_head = 8               ! bytes of the records, bytes in the pack
  integer, parameter :: largest_frame = 4227072      ! with a piece of 4 MiB as the last record
  integer, parameter :: large = 262144               ! bytes that are worth giving back
  character(len=1), allocatable :: packed(:), raw(:)

contains

  subroutine put_frame(records, goal, at)            ! behind the place at in goal, which moves on
    character(len=1), intent(in) :: records(:)
    character(len=1), intent(inout) :: goal(:)
    integer, intent(inout) :: at
    integer :: length, first, behind
    first = at + frame_head + 1
    call compress(records, goal(first:size(goal)), length)
    if (length == 0) then              ! as it is
      length = size(records)
      call copy_part(records, 1, goal, first, length)
    end if
    call put_number(goal, at + 1, ior(int(size(records), int64), ishft(int(length, int64), 32)))
    behind = at + (frame_head + length + 7)/8*8
    call clear_part(goal, first + length, behind)
    at = behind
  end subroutine put_frame

  ! Bytes of the records in the frame from the position on. If the frame is not compressed, those up to behind are read as well
  subroutine read_frame(n, frame, position, behind, bytes, is_done)
    integer, intent(in) :: n           ! of the pack
    integer, intent(in) :: frame, position, behind
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    character(len=1) :: head(frame_head)
    integer(int64) :: records, length
    integer :: done, now, at, c
    logical :: is_known
    call read_pack(n, frame, frame + frame_head + behind, head, is_done)
    if (.not. is_done) return
    records = iand(number_at(head, 1), 4294967295_int64)
    length = ishft(number_at(head, 1), -32)
    is_done = records <= largest_frame .and. position + size(bytes) <= records .and. frame + frame_head + length <= p(n)%size
    if (.not. is_done) return
    if (length == records) then
      call read_pack(n, frame + frame_head + position, frame + frame_head + behind, bytes, is_done)
      return
    end if
    is_known = .true.
    done = 0
    do while (done < size(bytes))
      c = (position + done)/chunk_size
      at = position + done - c*chunk_size
      now = min(size(bytes) - done, chunk_size - at)
      call read_chunk(p(n)%address + frame, c, at, bytes(done + 1:done + now), is_known)
      if (.not. is_known) exit
      done = done + now
    end do
    if (is_known) return
    call expand_frame(n, frame, int(records), int(length), position/chunk_size, is_done)
    if (is_done) call copy_part(raw, position + 1, bytes, 1, size(bytes))
  end subroutine read_frame

  subroutine expand_frame(n, frame, records, length, first, is_done)       ! into raw
    integer, intent(in) :: n, frame, records, length
    integer, intent(in) :: first       ! chunk that has to stay in memory, also if another one has the same slot
    logical, intent(out) :: is_done
    integer :: c, at
    is_done = length <= 2*largest_frame
    if (.not. is_done) return
    if (.not. allocated(packed)) allocate (packed(2*largest_frame), raw(largest_frame))
    at = frame + frame_head
    call read_pack(n, at, at + length, packed(1:length), is_done)
    if (is_done) call expand(packed(1:length), raw(1:records), is_done)
    if (.not. is_done) return
    do c = (records - 1)/chunk_size, 0, -1
      if (c /= first) call keep_chunk(p(n)%address + frame, c, raw(c*chunk_size + 1:min(records, (c + 1)*chunk_size)))
    end do
    call keep_chunk(p(n)%address + frame, first, raw(first*chunk_size + 1:min(records, (first + 1)*chunk_size)))
    if (length > large) call give_back(packed)
  end subroutine expand_frame
end module frames
