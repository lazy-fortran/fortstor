! Reading envelopes. A block is checked and made readable once, when it comes from the disk. The last ones stay in memory.
module blocks
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk, keep_near
  use byte_numbers, only: copy_part
  use envelopes, only: envelope, block_size, tag_size, header_size, unit, open_header, open_block, block_of, first_of_block, &
                       size_of_block, stored_size
  implicit none
  private
  public :: open_blocks, forget_blocks, forget_place, set_domain_key, domain_key, read_part, read_header, read_envelope, &
            chunk_size, read_chunk, keep_chunk, slot_count, place_of_part, keep_part, is_readable

  integer, parameter :: run_limit = 1048576/block_size, least_run = 131072/block_size, envelope_slots = 256
  integer :: slot_count = 67108864/block_size        ! blocks in memory. Less may be set before the start, at least 1024 for the largest frame
  integer, parameter :: chunk_size = block_size      ! of a frame that was expanded, see frames.f90
  integer(int64), parameter :: chunk_limit = 8388608/block_size         ! more than the chunks of a frame
  character(len=1) :: domain_key(32)
  logical :: is_readable = .true.      ! the disk gave what read_envelope asked for last, be it an envelope or not
  character(len=1), allocatable :: cached(:)         ! slot_count blocks
  integer(int64), allocatable :: cached_block(:)     ! address of the block in the slot, -1: none, below it: see chunk_key
  character(len=1), allocatable :: raw(:)            ! a run of blocks as they come from the disk
  type(envelope), allocatable :: e(:)                ! those that were read last
  integer(int64) :: e_address(envelope_slots)        ! -1: none
  integer :: e_kind(envelope_slots)
  integer(int64) :: run_end = -1       ! address behind the blocks that were read last, and their number
  integer :: run_length = 0

contains

  subroutine open_blocks()
    if (.not. allocated(cached)) then
      allocate (cached(slot_count*block_size), cached_block(slot_count))
      allocate (raw((run_limit + 1)*block_size), e(envelope_slots))
    end if
    call forget_blocks()
  end subroutine open_blocks

  subroutine forget_blocks()
    integer :: i
    do i = 1, slot_count
      cached_block(i) = -1
    end do
    do i = 1, envelope_slots
      e_address(i) = -1
    end do
  end subroutine forget_blocks

  subroutine forget_place(address, length)           ! something else is written there
    integer(int64), intent(in) :: address
    integer, intent(in) :: length
    integer :: i
    integer(int64) :: at
    do i = 1, slot_count
      at = cached_block(i)
      if (at < -1) at = (-2 - at)/chunk_limit*8
      if (at >= address .and. at < address + length) cached_block(i) = -1
    end do
    do i = 1, envelope_slots
      if (e_address(i) >= address .and. e_address(i) < address + length) e_address(i) = -1
    end do
  end subroutine forget_place

  subroutine set_domain_key(key)
    character(len=1), intent(in) :: key(:)
    integer :: i
    do i = 1, 32
      domain_key(i) = key(i)
    end do
  end subroutine set_domain_key

  function slot_of(address) result(r)
    integer(int64), intent(in) :: address
    integer :: r
    r = int(mod(address/block_size + 7*mod(address/unit, 16_int64), int(slot_count, int64))) + 1
  end function slot_of

  function chunk_key(address, c) result(r)           ! of chunk c, from 0, of the frame that stands there
    integer(int64), intent(in) :: address
    integer, intent(in) :: c
    integer(int64) :: r
    r = -2 - address/8*chunk_limit - c
  end function chunk_key

  function chunk_slot(address, c) result(r)
    integer(int64), intent(in) :: address
    integer, intent(in) :: c
    integer :: r
    r = int(mod(mod(address/8, slot_count - 3_int64) + c, int(slot_count, int64))) + 1
  end function chunk_slot

  subroutine read_chunk(address, c, at, bytes, is_known)         ! from the place at on
    integer(int64), intent(in) :: address
    integer, intent(in) :: c, at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_known
    integer :: slot
    slot = chunk_slot(address, c)
    is_known = cached_block(slot) == chunk_key(address, c)
    if (is_known) call copy_part(cached, (slot - 1)*block_size + at + 1, bytes, 1, size(bytes))
  end subroutine read_chunk

  subroutine keep_chunk(address, c, bytes)
    integer(int64), intent(in) :: address
    integer, intent(in) :: c
    character(len=1), intent(in) :: bytes(:)
    integer :: slot
    slot = chunk_slot(address, c)
    call copy_part(bytes, 1, cached, (slot - 1)*block_size + 1, size(bytes))
    cached_block(slot) = chunk_key(address, c)
  end subroutine keep_chunk

  ! Bytes of the content of an envelope from the position on, which counts from 0. More of it, up to the position behind, is likely
  ! to be wanted soon, so it is read at the same time
  subroutine read_part(address, length, kind, position, behind, bytes, is_done)
    integer(int64), intent(in) :: address
    integer, intent(in) :: length      ! of the content
    integer, intent(in) :: kind, position, behind
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: done, b, slot, first, now, s
    call find_envelope(address, length, kind, s, is_done)
    if (is_done) is_done = position >= 0 .and. position <= length - size(bytes)
    done = 0
    do while (is_done .and. done < size(bytes))
      b = block_of(position + done)
      slot = slot_of(address + int(b, int64)*block_size)
      if (cached_block(slot) /= address + int(b, int64)*block_size) then
        call load_blocks(address, s, b, block_of(position + size(bytes) - 1), &
                         block_of(min(behind, length) - 1), is_done)
      end if
      if (.not. is_done) return
      first = position + done - first_of_block(b)
      now = min(size(bytes) - done, size_of_block(e(s), b) - first)
      call copy_part(cached, (slot - 1)*block_size + first + 1, bytes, done + 1, now)
      done = done + now
    end do
  end subroutine read_part

  subroutine place_of_part(address, length, position, at, bytes) ! on the disk, for the content from this position to the end
    integer(int64), intent(in) :: address
    integer, intent(in) :: length, position
    integer(int64), intent(out) :: at, bytes
    at = address + int(block_of(position), int64)*block_size
    bytes = address + stored_size(length) - at
  end subroutine place_of_part

  subroutine keep_part(address, length, position)    ! and the header, for the next start
    integer(int64), intent(in) :: address
    integer, intent(in) :: length, position
    integer(int64) :: at, bytes
    call place_of_part(address, length, position, at, bytes)
    call keep_near(address, int(unit, int64))
    call keep_near(at, bytes)
  end subroutine keep_part

  subroutine find_envelope(address, length, kind, s, is_done)    ! s: its slot
    integer(int64), intent(in) :: address
    integer, intent(in) :: length, kind
    integer, intent(out) :: s
    logical, intent(out) :: is_done
    s = int(mod(address/unit + address/block_size, int(envelope_slots, int64))) + 1
    is_done = e_address(s) == address .and. e_kind(s) == kind
    if (.not. is_done) then
      e_address(s) = -1
      call read_header(address, kind, e(s), is_done)
      if (.not. is_done) return
      e_address(s) = address
      e_kind(s) = kind
    end if
    is_done = e(s)%size == length
  end subroutine find_envelope

  ! The blocks from the first to the wanted one. Who reads on where the last run ended gets twice as many as that run had, so that
  ! a whole file comes in few large runs, and a page here and there costs only itself
  subroutine load_blocks(start, s, first, wanted, last, is_done)
    integer(int64), intent(in) :: start
    integer, intent(in) :: s, first, wanted, last
    logical, intent(out) :: is_done
    integer(int64) :: address
    integer :: b, behind, length, slot, count
    count = max(wanted - first + 1, least_run)
    address = start + int(first, int64)*block_size
    if (address == run_end) count = max(count, 2*run_length)
    behind = max(first, min(last, first + min(count, run_limit) - 1))
    run_length = behind - first + 1
    run_end = address + int(run_length, int64)*block_size
    length = whole_units((behind - first)*block_size + size_of_block(e(s), behind) + tag_size)
    if (first == 0) length = whole_units(behind*block_size + size_of_block(e(s), behind) + tag_size + header_size)
    length = min(length, (behind - first + 1)*block_size)
    call read_disk(start + int(first, int64)*block_size, raw(1:length), is_done)
    if (.not. is_done) return
    do b = behind, first, -1           ! the first one has to stay, also if another one has the same slot
      address = start + int(b, int64)*block_size
      slot = slot_of(address)
      cached_block(slot) = -1
      call take_block(e(s), b, (b - first)*block_size, cached, (slot - 1)*block_size, is_done)
      if (is_done) cached_block(slot) = address
    end do
  end subroutine load_blocks

  function whole_units(n) result(r)
    integer, intent(in) :: n
    integer :: r
    r = (n + unit - 1)/unit*unit
  end function whole_units

  subroutine take_block(e, b, at, goal, behind, is_valid)        ! that stands in raw behind at. It goes behind the place in goal
    type(envelope), intent(in) :: e
    integer, intent(in) :: b, at, behind
    character(len=1), intent(inout) :: goal(:)
    logical, intent(out) :: is_valid
    integer :: from, n
    from = at
    if (b == 0) from = at + header_size
    n = size_of_block(e, b)
    call open_block(e, b, raw(from + 1:from + n + tag_size), is_valid)
    if (is_valid) call copy_part(raw, from + 1, goal, behind + 1, n)
  end subroutine take_block

  subroutine read_header(address, kind, e, is_valid)
    integer(int64), intent(in) :: address
    integer, intent(in) :: kind
    type(envelope), intent(inout) :: e
    logical, intent(out) :: is_valid
    call read_disk(address, raw(1:unit), is_valid)
    is_readable = is_valid
    if (is_valid) call open_header(e, domain_key, kind, raw(1:header_size), is_valid)
  end subroutine read_header

  ! Another envelope with all its content. It is not valid if it is damaged or has more than fits
  subroutine read_envelope(address, kind, e, content, is_valid)
    integer(int64), intent(in) :: address
    integer, intent(in) :: kind
    type(envelope), intent(inout) :: e
    character(len=1), intent(inout) :: content(:)
    logical, intent(out) :: is_valid
    integer :: b, last, length
    call read_header(address, kind, e, is_valid)
    if (is_valid) is_valid = e%size <= size(content)
    if (.not. is_valid) return
    last = block_of(max(0, e%size - 1))
    do b = 0, last
      length = whole_units(size_of_block(e, b) + tag_size)
      if (b == 0) length = whole_units(size_of_block(e, b) + tag_size + header_size)
      if (b > 0 .or. length > unit) then
        call read_disk(address + int(b, int64)*block_size, raw(1:length), is_valid)
        is_readable = is_valid
      end if
      if (is_valid) call take_block(e, b, 0, content, first_of_block(b), is_valid)
      if (.not. is_valid) return
    end do
  end subroutine read_envelope
end module blocks
