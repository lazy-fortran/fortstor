! The layered disk under random writes, reads, power cuts, faults of the slow device and losses of the local one:
! simulate SEED STEPS
program simulate
  use, intrinsic :: iso_fortran_env, only: int64
  use local_device, only: random, make_device, cut_power, exchange_device, set_seed, blocks_there, most_there, is_dead
  use objects, only: is_down, object_count, make_objects, hook, puts
  use kept_blocks, only: hold_here, let_all_go
  use layer_table, only: region, part_bytes, block_bytes, is_remote
  use layered_disk
  use layer_upload, only: upload_all
  implicit none
  integer, parameter :: regions = 14, sector = 4096, per_region = int(part_bytes)/sector, limit = 200*65536, &
                        sectors = int(block_bytes)/sector
  integer, parameter :: free = 0, open = 1, full = 2
  type :: model                        ! what has to be there: number of the bytes of each sector, 0: anything
    integer :: id(0:regions*per_region - 1) = 0, use(0:regions - 1) = free, behind(0:regions - 1) = 0
    integer :: current(3) = -1
  end type model
  type(model), save :: now, flushed, sending, saved
  logical :: is_first, is_saved = .false., is_done
  integer :: next_id = 0, step, steps, seed, i, cuts = 0, losses = 0, refused = 0, uploads = 0, cold = 0, held = -1, stayed = 0
  character(len=20) :: word
  procedure(on_way), pointer :: p
  call get_command_argument(1, word)
  read (word, *) seed
  call get_command_argument(2, word)
  read (word, *) steps
  call set_seed(seed)
  p => on_way
  hook => p
  call make_objects()
  call make_device(regions*int(part_bytes))
  call reopen()
  do step = 1, steps
    call act(random(1000))
    if (blocks_there > limit/65536) call fail('more on the local device than allowed')
  end do
  is_down = .false.
  do i = 1, 40
    call upload_all(is_done, alone)
    if (is_dead) call come_back()
  end do
  hook => null()
  is_down = .false.
  do i = 1, 40
    call upload_all(is_done, alone)
    call come_back_if_dead()
  end do
  if (object_count() /= sum(region%pieces)) call fail('objects that nothing needs')
  call hold_one()
  call check_all()                     ! more than fits, so all that may go goes
  call hold_one()
  call check_owner()
  print '(a, i0, a, 8(i0, a))', 'seed ', seed, ': ', cuts, ' cuts, ', losses, ' losses, ', uploads, ' lists, ', refused, &
    ' refused, ', cold, ' cold, ', puts, ' objects, ', most_there, ' blocks at most, ', stayed, ' held'
contains
  subroutine alone(send, regions)
    interface
      recursive subroutine send()
      end subroutine send
    end interface
    integer, intent(in) :: regions
    if (regions >= 0) call send()
  end subroutine alone

  subroutine fail(text)
    character(len=*), intent(in) :: text
    print '(a, i0, a, i0, 2a)', 'FAILS seed ', seed, ' step ', step, ': ', text
    error stop
  end subroutine fail

  recursive subroutine act(n)
    integer, intent(in) :: n
    if (n < 420) then
      call append(random(3) + 1)
    else if (n < 480) then
      call write_start(random(2))
    else if (n < 580) then
      call flush()
    else if (n < 640) then
      call give_free()
    else if (n < 940) then
      call read_some()
    else if (n < 980) then
      is_first = .true.
      call upload_all(is_done, alone)
      if (is_dead) call come_back()
    else if (n < 984) then
      is_down = .not. is_down
      if (random(3) > 0) is_down = .false.
    else if (n < 988) then
      is_dead = .true.
      call come_back()
    else if (n < 992) then
      call lose()
    else
      call hold_one()
    end if
  end subroutine act

  subroutine on_way(is_list, is_stored)              ! while the upload waits for the slow device
    logical, intent(in) :: is_list, is_stored
    integer :: k
    if (is_dead) return
    if (is_first) sending = now
    is_first = .false.
    if (is_list) then
      saved = sending
      is_saved = .true.
      uploads = uploads + 1
    end if
    if (is_stored .and. is_list) is_dead = random(4) == 0
    if (is_stored .and. is_list) return
    do k = 1, random(6)
      call act(random(940))
    end do
    if (random(60) == 0) is_down = .true.
    if (random(60) == 0) is_dead = .true.
  end subroutine on_way

  subroutine fill(id, b)
    integer, intent(in) :: id
    character(len=1), intent(out) :: b(:)
    integer(int64) :: s
    integer :: i, j
    s = id*2654435761_int64 + 1
    do i = 1, sector, 8
      s = ieor(s, ishft(s, 13))
      s = ieor(s, ishft(s, -7))
      s = ieor(s, ishft(s, 17))
      do j = 0, 7
        b(i + j) = achar(int(iand(ishft(s, -8*j), 255_int64)))
      end do
    end do
  end subroutine fill

  subroutine write_some(at, count)     ! sectors
    integer, intent(in) :: at, count
    character(len=1), allocatable :: b(:)
    integer :: k
    logical :: is_written
    allocate (b(count*sector))
    do k = 0, count - 1
      next_id = next_id + 1
      call fill(next_id, b(k*sector + 1:(k + 1)*sector))
    end do
    call layered_write(int(at, int64)*sector, b, is_written)
    if (is_written) now%id(at:at + count - 1) = [(next_id - count + 1 + k, k=0, count - 1)]
    if (.not. is_written) refused = refused + 1
    if (.not. is_written .and. .not. is_dead .and. .not. is_down .and. at >= 2*per_region) then
      if (layered_room() > 100*65536) call fail('no room for a write')
    end if
    if (is_written .and. at >= 2*per_region) now%behind(at/per_region) = mod(at, per_region) + count
  end subroutine write_some

  subroutine append(stream)
    integer, intent(in) :: stream
    integer :: r, n
    n = random(40) + 1
    r = now%current(stream)
    if (r >= 0) then
      if (now%behind(r) + n > per_region) then
        now%use(r) = full
        r = -1
      end if
    end if
    if (r < 0) then
      do r = 2, regions - 1
        if (now%use(r) == free .and. flushed%use(r) == free .and. is_layered_ready(r*part_bytes)) exit
      end do
      now%current(stream) = -1
      if (r == regions) return
      now%current(stream) = r
      now%use(r) = open
      now%behind(r) = 0
    end if
    call write_some(r*per_region + now%behind(r), n)
  end subroutine append

  subroutine write_start(r)            ! only after what it tells has been flushed
    integer, intent(in) :: r
    logical :: is_flushed
    call flush()
    call write_some(r*per_region + random(2), 1)
    if (is_dead) return
    call layered_flush(is_flushed)
    if (is_flushed) flushed = now
  end subroutine write_start

  subroutine flush()
    logical :: is_flushed
    call layered_flush(is_flushed)
    if (is_flushed) flushed = now
  end subroutine flush

  subroutine give_free()               ! after a flush nothing leads there any more
    integer :: r
    r = 2 + random(regions - 2)
    if (now%use(r) /= full) return
    if (held/per_region == r) held = -1
    now%use(r) = free
    now%behind(r) = 0
    now%id(r*per_region:(r + 1)*per_region - 1) = 0
    call flush()
    if (is_dead) return
    if (flushed%use(r) == free) call layered_free(r*part_bytes)
  end subroutine give_free

  subroutine check(at, count, is_right)
    integer, intent(in) :: at, count
    logical, intent(out) :: is_right
    character(len=1) :: b(count*sector), c(sector)
    integer :: k
    integer(int64) :: before
    before = blocks_fetched
    if (random(2) == 0) then
      call layered_read(int(at, int64)*sector, b, is_right)
    else
      call read_in_rounds(int(at, int64)*sector, b, is_right)
    end if
    if (blocks_fetched > before) cold = cold + 1
    if (is_right) then
      do k = 0, count - 1
        if (now%id(at + k) == 0) cycle
        call fill(now%id(at + k), c)
        if (any(c /= b(k*sector + 1:(k + 1)*sector))) then
          print *, 'region', at/per_region, 'sector', mod(at, per_region) + k
          call fail('other bytes')
        end if
      end do
    end if
  end subroutine check

  subroutine read_in_rounds(at, b, is_right)         ! as threads with one lock do. The read itself never fetches
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: b(:)
    logical, intent(out) :: is_right
    type(disk_parts) :: parts
    integer(int64) :: before
    integer :: round, i
    logical :: is_fetched
    do round = 1, 4
      before = blocks_fetched
      call only_present(.true.)
      call layered_read(at, b, is_right)
      call only_present(.false.)
      call take_missing(parts)
      if (blocks_fetched /= before) call fail('a read of present blocks has fetched some')
      if (is_right .neqv. parts%count == 0) call fail('a missing part without a note')
      if (is_right) return
      do i = 1, parts%count
        call fetch_part(parts%at(i), parts%length(i), is_fetched)
        if (.not. is_fetched) return
      end do
    end do
    call layered_read(at, b, is_right)               ! there may be no room for them
  end subroutine read_in_rounds

  subroutine read_some()
    integer :: at, count
    logical :: is_right
    count = random(40) + 1
    at = random(regions*per_region - count)
    if (random(2) == 0) at = (random(regions/4 + 1) + 2)*per_region + random(200)
    call check(at, count, is_right)
    if (.not. is_right .and. .not. is_down .and. .not. is_dead) call fail('no answer')
  end subroutine read_some

  subroutine hold_one()                ! block that has to stay on the local device. The one before did, whatever was read since
    integer(int64) :: before
    logical :: is_right
    before = blocks_fetched
    if (held >= 0) call check(held, sectors, is_right)
    if (held >= 0 .and. blocks_fetched > before) call fail('a block that was held is gone')
    if (held >= 0) stayed = stayed + 1
    call let_all_go()
    held = (random(regions - 2) + 2)*per_region + random(per_region/sectors)*sectors
    call hold_here(int(held/sectors, int64))
    call check(held, sectors, is_right)              ! one use alone would not keep it
    if (.not. is_right .or. is_remote(held/sectors + 1)) held = -1             ! there was no room for it
  end subroutine hold_one

  subroutine check_all()
    integer :: at
    logical :: is_right
    do at = 0, regions*per_region - 64, 64
      call check(at, 64, is_right)
      if (.not. is_right) call fail('unreadable')
    end do
  end subroutine check_all

  subroutine reopen()
    logical :: is_open
    is_dead = .false.
    held = -1
    call open_layered(regions, int(limit, int64), is_open)
    if (.not. is_open) call fail('does not open')
    if (blocks_there > limit/65536) call fail('more there after the start than allowed')
  end subroutine reopen

  subroutine come_back_if_dead()
    if (is_dead) call come_back()
  end subroutine come_back_if_dead

  subroutine come_back()
    integer :: r, at
    logical :: is_right, was_down
    cuts = cuts + 1
    call cut_power(random(3) == 0)
    do at = 0, 2*per_region - 1        ! a start record that was being written is the old or the new one
      if (now%id(at) /= flushed%id(at)) flushed%id(at) = 0
    end do
    now = flushed
    was_down = is_down
    call reopen()
    if (random(10) > 0) return
    is_down = .false.
    do r = 0, regions - 1
      if (now%use(r) /= free .or. r < 2) then
        do at = r*per_region, (r + 1)*per_region - 64, 64
          call check(at, 64, is_right)
        end do
      end if
    end do
    is_down = was_down
  end subroutine come_back

  subroutine check_owner()             ! somebody else went on with the objects, then the old device comes back
    type(model) :: old
    logical :: is_right
    old = now
    call flush()
    call exchange_device()
    call reopen()
    call check_all()
    call write_start(0)
    do i = 1, 20
      call upload_all(is_right, alone)
    end do
    if (.not. is_right) call fail('a new device cannot go on')
    call exchange_device()
    call reopen()
    now = old
    call write_start(0)
    do i = 1, 20
      call upload_all(is_right, alone)
      if (is_right) call fail('two devices write the same objects')
    end do
  end subroutine check_owner

  recursive subroutine lose()          ! a new local device. Then the ends of regions, which are only on the slow one, go on
    type(model) :: nothing
    integer :: k
    losses = losses + 1
    is_down = .false.
    now = nothing
    if (is_saved) now = saved
    flushed = now
    call make_device(regions*int(part_bytes))
    call reopen()
    if (random(3) == 0) call check_all()
    do k = 1, random(12)
      call act(random(640))
      if (random(4) == 0) call read_some()
    end do
    if (random(3) > 0) return
    is_dead = .true.
    call come_back()
    call check_all()
  end subroutine lose
end program simulate
