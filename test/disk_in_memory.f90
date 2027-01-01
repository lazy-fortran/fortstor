! A disk for tests. What was written but not flushed may be lost at a power cut, in units of 512 bytes and in any choice.
module store_disk
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: copy_part, put_number
  implicit none
  private
  external :: put_byte
  public :: disk_bytes, read_disk, write_disk, flush_disk, random_bytes, free_region, is_region_ready, open_disk, cut_power, &
            give_back, give_back_numbers, reads, bytes_read, &
            read_ahead, keep_near, forget_near, writes_left, damage_log, hide_log, damaged_kind, wipe, show_disk, random

  integer, parameter :: sector = 512, region = 67108864
  integer, allocatable :: filled(:)    ! bytes of each region up to the last one written
  character(len=1), allocatable :: now(:), safe(:)   ! what a reader sees, what is there after a power cut
  logical, allocatable :: is_dirty(:)
  integer, allocatable :: dirty(:)
  integer :: dirty_count = 0
  integer(int64) :: state = 88172645463325252_int64
  integer :: writes_left = -1                        ! then the disk refuses everything. -1: never
  integer :: damaged_kind = 0          ! the next envelope of this kind gets a wrong bit, and the disk does not tell
  integer, parameter :: place_limit = 20000
  integer :: places(place_limit), lengths(place_limit), writes = 0       ! for show_disk
  integer :: reads = 0
  integer(int64) :: bytes_read = 0                                       ! both since somebody set them to 0
  integer(int64) :: last_change = 0, change_before = 0, hidden = -1              ! hidden: a place that cannot be read

contains

  function random(limit) result(r)     ! from 0 to limit - 1. Marsaglia, Xorshift RNGs (2003)
    integer, intent(in) :: limit
    integer :: r
    state = ieor(state, ishft(state, 13))
    state = ieor(state, ishft(state, -7))
    state = ieor(state, ishft(state, 17))
    r = int(mod(iand(state, 4294967295_int64), int(limit, int64)))
  end function random

  subroutine random_bytes(b)
    character(len=1), intent(inout) :: b(:)
    integer :: i
    do i = 1, size(b)
      b(i) = achar(random(256))
    end do
  end subroutine random_bytes

  function disk_bytes() result(r)
    integer(int64) :: r
    r = size(now)
  end function disk_bytes

  subroutine open_disk(length)
    integer, intent(in) :: length
    integer :: i
    allocate (now(length), safe(length), is_dirty(length/sector), dirty(length/sector))
    do i = 1, length/sector
      is_dirty(i) = .false.
    end do
    allocate (filled((length + region - 1)/region))
    do i = 1, size(filled)
      filled(i) = 0
    end do
  end subroutine open_disk

  subroutine read_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = at >= 0 .and. at + size(bytes) <= size(now) .and. mod(at, 4096_int64) == 0 .and. mod(size(bytes), 4096) == 0
    if (hidden >= at .and. hidden < at + size(bytes)) is_done = .false.
    if (is_done) call copy_part(now, int(at) + 1, bytes, 1, size(bytes))
    reads = reads + 1
    bytes_read = bytes_read + size(bytes)
  end subroutine read_disk

  subroutine read_ahead(at, length)    ! every place is equally near
    integer(int64), intent(in) :: at(:), length(:)
    if (size(at) /= size(length)) stop 1
  end subroutine read_ahead

  subroutine keep_near(at, length)
    integer(int64), intent(in) :: at, length
    if (at < 0 .or. length < 1) stop 1
  end subroutine keep_near

  subroutine forget_near()
  end subroutine forget_near

  subroutine give_back(bytes)          ! a program must not read them again before it has written them
    character(len=1), intent(inout) :: bytes(:)
    integer :: i
    do i = 1, size(bytes)
      bytes(i) = achar(90)
    end do
  end subroutine give_back

  subroutine give_back_numbers(numbers)
    integer(int64), intent(inout) :: numbers(:)
    integer :: i
    do i = 1, size(numbers)
      numbers(i) = 90
    end do
  end subroutine give_back_numbers

  subroutine write_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: s, length
    is_done = at >= 0 .and. at + size(bytes) <= size(now) .and. mod(at, 4096_int64) == 0 .and. mod(size(bytes), 4096) == 0 &
      .and. writes_left /= 0
    if (.not. is_done) return
    length = size(bytes)
    writes = writes + 1
    s = int(at)/region + 1
    filled(s) = max(filled(s), int(at) - (s - 1)*region + length)
    if (writes <= place_limit) places(writes) = int(at)
    if (writes <= place_limit) lengths(writes) = length
    if (writes_left > 0) writes_left = writes_left - 1
    if (writes_left == 0) length = min(length, random(2*length/sector + 1)*sector)   ! the cut comes during this write or behind it
    if (ichar(bytes(9)) == 3) then     ! its kind, see FORMAT.md
      change_before = last_change
      last_change = at
    end if
    call copy_part(bytes, 1, now, int(at) + 1, length)
    if (damaged_kind > 0 .and. ichar(bytes(9)) == damaged_kind) then
      now(int(at) + 200) = achar(ieor(ichar(now(int(at) + 200)), 1))
      damaged_kind = 0
    end if
    do s = int(at)/sector + 1, (int(at) + length)/sector
      if (is_dirty(s)) cycle
      is_dirty(s) = .true.
      dirty_count = dirty_count + 1
      dirty(dirty_count) = s
    end do
    is_done = writes_left /= 0
  end subroutine write_disk

  subroutine free_region(address)      ! whoever still needs it finds nothing, also after a power cut
    integer(int64), intent(in) :: address
    integer :: r
    if (writes_left == 0) return
    r = int(address)/region + 1
    if (filled(r) > 0) call wipe(int(address), filled(r))
    filled(r) = 0
  end subroutine free_region

  function is_region_ready(address) result(is_ready)             ! not always, as if an upload still read it
    integer(int64), intent(in) :: address
    logical :: is_ready
    is_ready = address >= 0
  end function is_region_ready

  subroutine flush_disk(is_done)
    logical, intent(out) :: is_done
    integer :: i
    is_done = writes_left /= 0
    if (.not. is_done) return
    do i = 1, dirty_count
      call copy_part(now, (dirty(i) - 1)*sector + 1, safe, (dirty(i) - 1)*sector + 1, sector)
      is_dirty(dirty(i)) = .false.
    end do
    dirty_count = 0
  end subroutine flush_disk

  subroutine cut_power(share)          ! of 100 sectors that were not flushed, so many survive. -1: only the last write
    integer, intent(in) :: share
    integer :: i, at, chance
    logical :: is_done, is_by_write
    if (share == -1) call keep_last()
    is_by_write = random(2) == 0       ! what was written at once is there or not. Otherwise each sector for itself
    chance = random(100)
    do i = 1, dirty_count
      at = (dirty(i) - 1)*sector + 1
      if (.not. is_by_write) chance = random(100)
      if (is_by_write .and. i > 1) then
        if (dirty(i) /= dirty(i - 1) + 1) chance = random(100)
      end if
      if (chance >= share) call copy_part(safe, at, now, at, sector)
    end do
    writes_left = -1
    call flush_disk(is_done)
  end subroutine cut_power

  subroutine keep_last()               ! as if the disk had done it first
    integer :: i, s
    do i = 1, dirty_count
      s = (dirty(i) - 1)*sector
      if (s >= places(writes) .and. s < places(writes) + lengths(writes)) then
        call copy_part(now, s + 1, safe, s + 1, sector)
      end if
    end do
  end subroutine keep_last

  subroutine damage_log()              ! one bit in the change before the last one
    integer :: at
    at = int(change_before) + 200
    now(at) = achar(ieor(ichar(now(at)), 1))
  end subroutine damage_log

  subroutine hide_log(is_hidden)       ! the last change
    logical, intent(in) :: is_hidden
    hidden = -1
    if (is_hidden) hidden = last_change
  end subroutine hide_log

  subroutine wipe(at, count)
    integer, intent(in) :: at, count
    integer :: i
    do i = at + 1, at + count
      now(i) = achar(0)
      safe(i) = achar(0)
    end do
  end subroutine wipe

  subroutine show_disk()               ! to the output: address and length in 8 bytes each and the bytes, for all that was written
    character(len=1) :: head(16)
    integer :: i, j
    do i = 1, min(writes, place_limit)
      call put_number(head, 1, int(places(i), int64))
      call put_number(head, 9, int(lengths(i), int64))
      do j = 1, 16
        call put_byte(ichar(head(j)))
      end do
      do j = 1, lengths(i)
        call put_byte(ichar(now(places(i) + j)))
      end do
    end do
  end subroutine show_disk
end module store_disk
