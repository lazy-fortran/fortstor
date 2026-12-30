! Local device in memory for tests. What was not synced is lost at a power cut or stays, by chance for each 4096 bytes
module local_device
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: read_journal, append_journal, sync_journal, replace_journal, is_device_empty, device_read, device_read_at_hand, &
            device_write, device_sync, &
            device_free, random_number_64, random, make_device, cut_power, exchange_device, &
            set_seed, blocks_there, is_dead, most_there
  integer, parameter :: sector = 4096, block = 65536
  character(len=1), allocatable :: now(:), safe(:), notes(:)
  logical, allocatable :: is_dirty(:), is_there_now(:), is_at_hand(:)      ! the last: read or written, and not forgotten since
  integer :: safe_notes = 0, blocks_there = 0, most_there = 0
  logical :: is_dead = .false.         ! the power is gone, nothing has an effect any more
  integer(int64) :: state = 88172645463325252_int64
contains
  function random(n) result(r)         ! from 0 to n - 1
    integer, intent(in) :: n
    integer :: r
    state = ieor(state, ishft(state, 13))
    state = ieor(state, ishft(state, -7))
    state = ieor(state, ishft(state, 17))
    r = int(mod(iand(state, 4294967295_int64), int(n, int64)))
  end function random
  subroutine set_seed(n)
    integer, intent(in) :: n
    integer :: i, ignored
    state = ieor(state, n*2654435761_int64)
    do i = 1, 20
      ignored = random(2)
    end do
  end subroutine set_seed
  subroutine exchange_device()         ! the device and another one that was put aside
    character(len=1), allocatable, save :: other(:), other_notes(:)
    character(len=1), allocatable :: b(:)
    integer :: i
    logical :: is_done
    call device_sync(is_done)
    call move_alloc(now, b)
    call move_alloc(other, now)
    call move_alloc(b, other)
    if (allocated(notes)) call move_alloc(notes, b)
    if (allocated(other_notes)) call move_alloc(other_notes, notes)
    if (allocated(b)) call move_alloc(b, other_notes)
    if (.not. allocated(now)) allocate (now(size(other)), source=achar(0))
    safe = now
    safe_notes = 0
    if (allocated(notes)) safe_notes = size(notes)
    do i = 1, size(is_there_now)
      is_there_now(i) = any(now((i - 1)*block + 1:i*block) /= achar(0))
    end do
    blocks_there = count(is_there_now)
  end subroutine exchange_device
  subroutine random_number_64(n)
    integer(int64), intent(out) :: n
    n = random(1000000)
    n = state
  end subroutine random_number_64
  subroutine make_device(length)       ! empty
    integer, intent(in) :: length
    if (allocated(now)) deallocate (now, safe, is_dirty, is_there_now, is_at_hand)
    if (allocated(notes)) deallocate (notes)
    allocate (now(length), safe(length), source=achar(0))
    allocate (is_dirty(length/sector), is_there_now(length/block), source=.false.)
    allocate (is_at_hand(length/sector), source=.false.)
    blocks_there = 0
    safe_notes = 0
  end subroutine make_device
  function is_device_empty() result(r)
    logical :: r
    r = blocks_there == 0
  end function is_device_empty
  subroutine device_read(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = .not. is_dead
    bytes = now(at + 1:at + size(bytes))
    is_at_hand(at/sector + 1:(at + size(bytes) - 1)/sector + 1) = .true.
  end subroutine device_read
  subroutine device_read_at_hand(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    if (random(4) == 0) is_at_hand(at/sector + 1) = .false.
    is_done = .not. is_dead .and. all(is_at_hand(at/sector + 1:(at + size(bytes) - 1)/sector + 1))
    if (is_done) bytes = now(at + 1:at + size(bytes))
  end subroutine device_read_at_hand
  subroutine device_write(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: i
    is_done = .not. is_dead
    if (is_dead) return
    now(at + 1:at + size(bytes)) = bytes
    is_dirty(at/sector + 1:(at + size(bytes) - 1)/sector + 1) = .true.
    do i = int(at/block) + 1, int((at + size(bytes) - 1)/block) + 1
      if (.not. is_there_now(i)) blocks_there = blocks_there + 1
      is_there_now(i) = .true.
    end do
    most_there = max(most_there, blocks_there)
  end subroutine device_write
  subroutine device_sync(is_done)
    logical, intent(out) :: is_done
    integer :: i
    is_done = .not. is_dead
    if (is_dead) return
    do i = 1, size(is_dirty)
      if (is_dirty(i)) safe((i - 1)*sector + 1:i*sector) = now((i - 1)*sector + 1:i*sector)
    end do
    is_dirty = .false.
  end subroutine device_sync
  subroutine device_free(at, length, is_done)        ! may reach the disk before anything else does
    integer(int64), intent(in) :: at, length
    logical, intent(out) :: is_done
    integer :: i
    is_done = .not. is_dead
    if (is_dead) return
    now(at + 1:at + length) = achar(0)
    if (random(2) == 0) safe(at + 1:at + length) = achar(0)
    is_dirty(at/sector + 1:(at + length)/sector) = .true.
    do i = int(at/block) + 1, int((at + length)/block)
      if (is_there_now(i)) blocks_there = blocks_there - 1
      is_there_now(i) = .false.
    end do
  end subroutine device_free
  subroutine read_journal(b, is_there)
    character(len=1), allocatable, intent(out) :: b(:)
    logical, intent(out) :: is_there
    is_there = allocated(notes)
    if (is_there) b = notes
  end subroutine read_journal
  subroutine append_journal(at, b, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in) :: b(:)
    logical, intent(out) :: is_done
    is_done = .not. is_dead
    if (is_dead) return
    notes = [notes(1:at), b]
    safe_notes = min(safe_notes, int(at))
  end subroutine append_journal
  subroutine sync_journal(is_done)
    logical, intent(out) :: is_done
    is_done = .not. is_dead
    if (is_done) safe_notes = size(notes)
  end subroutine sync_journal
  subroutine replace_journal(b, is_done)
    character(len=1), intent(in) :: b(:)
    logical, intent(out) :: is_done
    is_done = .not. is_dead
    if (is_dead) return
    notes = b
    safe_notes = size(notes)
  end subroutine replace_journal
  subroutine cut_power(is_all_kept)    ! or a kill, which loses nothing
    logical, intent(in) :: is_all_kept
    integer :: i, share
    share = random(101)
    if (is_all_kept) share = 101
    do i = 1, size(is_dirty)
      if (.not. is_dirty(i)) cycle
      if (random(100) >= share) now((i - 1)*sector + 1:i*sector) = safe((i - 1)*sector + 1:i*sector)
      if (any(now((i - 1)*sector + 1:i*sector) /= achar(0)) .and. .not. is_there_now((i - 1)/16 + 1)) then
        is_there_now((i - 1)/16 + 1) = .true.        ! a hole that did not reach the disk
        blocks_there = blocks_there + 1
      end if
    end do
    safe = now
    is_dirty = .false.
    if (.not. allocated(notes) .or. is_all_kept) return
    share = safe_notes + random(size(notes) - safe_notes + 1)
    notes = notes(1:share)
    if (share > safe_notes .and. random(2) == 0) notes(share) = achar(ieor(ichar(notes(share)), 5))
    safe_notes = size(notes)
  end subroutine cut_power
end module local_device
