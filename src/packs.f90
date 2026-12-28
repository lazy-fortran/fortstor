! Packs on the disk and the blocks of them that were read last. A block is checked and made readable once, when it comes
! from the disk.
module packs
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk
  use byte_numbers, only: copy_part
  use envelopes, only: envelope, block_size, tag_size, header_size, unit, open_header, open_block, block_of, first_of_block, &
                       size_of_block, kind_pack
  implicit none
  private
  public :: pack, p, pack_count, pack_limit, open_packs, add_pack, drop_pack, close_pack_gaps, forget_packs, read_part, &
            set_domain_key, read_header, read_envelope, domain_key

  integer, parameter :: slot_count = 1024, run_limit = 16, pack_slots = 65536
  type :: pack
    integer(int64) :: address
    integer :: size                    ! of the content
    integer :: next                    ! with the same slot
    logical :: is_open                 ! e is valid
    character(len=1) :: hash(32)       ! of the whole envelope
    type(envelope) :: e
  end type pack
  type(pack), allocatable :: p(:)
  integer, allocatable :: pack_slot(:)               ! first pack with these lowest bits of its address
  integer :: pack_count = 0, pack_limit = 0
  character(len=1) :: domain_key(32)
  character(len=1), allocatable :: cached(:)         ! slot_count blocks
  integer(int64) :: cached_block(slot_count)         ! address of the block in the slot, -1: none
  character(len=1), allocatable :: raw(:)            ! a run of blocks as they come from the disk

contains

  subroutine open_packs(limit)
    integer, intent(in) :: limit
    pack_limit = limit
    allocate (p(limit), pack_slot(pack_slots), cached(slot_count*block_size), raw((run_limit + 1)*block_size))
    call forget_packs()
  end subroutine open_packs

  subroutine forget_packs()
    integer :: i
    pack_count = 0
    do i = 1, pack_slots
      pack_slot(i) = 0
    end do
    do i = 1, slot_count
      cached_block(i) = -1
    end do
  end subroutine forget_packs

  subroutine set_domain_key(key)
    character(len=1), intent(in) :: key(:)
    integer :: i
    do i = 1, 32
      domain_key(i) = key(i)
    end do
  end subroutine set_domain_key

  subroutine add_pack(address, length, hash, n)      ! or finds it. n is 0 if there are too many
    integer(int64), intent(in) :: address
    integer, intent(in) :: length
    character(len=1), intent(in) :: hash(:)
    integer, intent(out) :: n
    integer :: i, s
    s = int(iand(address/unit, pack_slots - 1_int64)) + 1
    n = pack_slot(s)
    do while (n /= 0)
      if (p(n)%address == address) return
      n = p(n)%next
    end do
    if (pack_count == pack_limit) return
    pack_count = pack_count + 1
    n = pack_count
    p(n)%next = pack_slot(s)
    pack_slot(s) = n
    p(n)%address = address
    p(n)%size = length
    p(n)%is_open = .false.
    do i = 1, 32
      p(n)%hash(i) = hash(i)
    end do
  end subroutine add_pack

  subroutine drop_pack(n)              ! its number is free again after close_pack_gaps
    integer, intent(in) :: n
    integer :: s, i
    s = int(iand(p(n)%address/unit, pack_slots - 1_int64)) + 1
    i = pack_slot(s)
    if (i == n) pack_slot(s) = p(n)%next
    do while (i /= n)
      if (p(i)%next == n) then
        p(i)%next = p(n)%next
        exit
      end if
      i = p(i)%next
    end do
    p(n)%address = -1
    do i = 1, slot_count               ! other packs will stand at its place
      cached_block(i) = -1
    end do
  end subroutine drop_pack

  subroutine close_pack_gaps(place)    ! place(n) becomes the new number of pack n, 0 if it was dropped
    integer, intent(inout) :: place(:)
    integer :: i, n, s
    do i = 1, pack_slots
      pack_slot(i) = 0
    end do
    n = 0
    do i = 1, pack_count
      place(i) = 0
      if (p(i)%address <= 0) cycle
      n = n + 1
      place(i) = n
      if (n < i) p(n) = p(i)
      s = int(iand(p(n)%address/unit, pack_slots - 1_int64)) + 1
      p(n)%next = pack_slot(s)
      pack_slot(s) = n
    end do
    pack_count = n
  end subroutine close_pack_gaps

  function slot_of(address) result(r)
    integer(int64), intent(in) :: address
    integer :: r
    r = int(mod(address/block_size + 7*mod(address/unit, 16_int64), int(slot_count, int64))) + 1
  end function slot_of

  ! Bytes of the content of a pack from the position on, which counts from 0. More of the pack, up to the position behind, is likely
  ! to be wanted soon, so it is read at the same time
  subroutine read_part(n, position, behind, bytes, is_done)
    integer, intent(in) :: n, position, behind
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: done, b, slot, first, now
    call open_pack(n, is_done)
    if (is_done) is_done = position >= 0 .and. position + size(bytes) <= p(n)%size
    done = 0
    do while (is_done .and. done < size(bytes))
      b = block_of(position + done)
      slot = slot_of(p(n)%address + int(b, int64)*block_size)
      if (cached_block(slot) /= p(n)%address + int(b, int64)*block_size) call load_blocks(n, b, block_of(behind - 1), is_done)
      if (.not. is_done) return
      first = position + done - first_of_block(b)
      now = min(size(bytes) - done, size_of_block(p(n)%e, b) - first)
      call copy_part(cached, (slot - 1)*block_size + first + 1, bytes, done + 1, now)
      done = done + now
    end do
  end subroutine read_part

  subroutine open_pack(n, is_done)
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    is_done = p(n)%is_open
    if (is_done) return
    call read_header(p(n)%address, kind_pack, p(n)%e, is_done)
    if (is_done) is_done = p(n)%e%size == p(n)%size
    p(n)%is_open = is_done
  end subroutine open_pack

  subroutine load_blocks(n, first, last, is_done)    ! the first and some that follow
    integer, intent(in) :: n, first, last
    logical, intent(out) :: is_done
    integer(int64) :: address
    integer :: b, behind, length, slot
    behind = max(first, min(last, first + run_limit - 1))
    length = whole_units((behind - first)*block_size + size_of_block(p(n)%e, behind) + tag_size)
    if (first == 0) length = whole_units(behind*block_size + size_of_block(p(n)%e, behind) + tag_size + header_size)
    length = min(length, (behind - first + 1)*block_size)
    call read_disk(p(n)%address + int(first, int64)*block_size, raw(1:length), is_done)
    if (.not. is_done) return
    do b = first, behind
      address = p(n)%address + int(b, int64)*block_size
      slot = slot_of(address)
      cached_block(slot) = -1
      call take_block(p(n)%e, b, (b - first)*block_size, cached, (slot - 1)*block_size, is_done)
      if (.not. is_done) return
      cached_block(slot) = address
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
      if (b > 0 .or. length > unit) call read_disk(address + int(b, int64)*block_size, raw(1:length), is_valid)
      if (is_valid) call take_block(e, b, 0, content, first_of_block(b), is_valid)
      if (.not. is_valid) return
    end do
  end subroutine read_envelope
end module packs
