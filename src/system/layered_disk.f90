! A disk of which all is kept as objects on a slow device and a limited part on a fast local one. Regions 2 and up are written from
! their start to their end, and a write further ahead replaces all behind it. The first 64 KiB of regions 0 and 1 change in place.
! Objects never change. A list of them, replaced as a whole, tells a state that the disk had at one moment.
module layered_disk
  use, intrinsic :: iso_fortran_env, only: int64
  use kept_blocks, only: open_kept, enter_block, use_block, leave_block, next_to_go, most_held
  use layer_table, only: region_state, part_bytes, block_bytes, region_blocks, piece_limit, region, is_remote, &
                         writer, next_object, seen_writer, open_table, load_table, save_table, note, sync_notes, shorten_journal, &
                         cut_region, add_piece, note_cut, note_bound, note_piece, note_remote, note_local, note_upload
  use local_device, only: is_device_empty, device_read, device_read_at_hand, device_write, device_sync, device_free, &
                          random_number_64
  use object_list, only: name_of, read_list
  use objects, only: get_object, object_there
  use layer_lock, only: hold, release, wait_for_upload
  implicit none
  private
  public :: open_layered, layered_read, layered_write, layered_flush, layered_free, is_layered_ready, layered_room, &
            bytes_to_upload, blocks_held, blocks_fetched, disk_parts, only_present, take_missing, fetch_part
  ! for layer_upload
  public :: sent, dropped, is_sending, is_waiting, is_swept, place_of, read_bytes, sync_all, enter_if_clean, empty_region

  integer(int64), parameter :: bound_step = 16777216_int64
  integer, parameter :: run_limit = 17, leaving_limit = 256
  integer(int64), parameter :: held_limit = 16384    ! blocks for the next start
  type :: disk_parts                   ! that reads missed in memory. Each is in one region
    integer :: count = 0, length(64) = 0
    integer(int64) :: at(64) = 0
    logical :: is_far(64) = .false.    ! some of it has to come from the slow device, else from the local one
  end type disk_parts
  type(disk_parts) :: missing
  logical :: shall_wait = .true.       ! a read of the store fetches what is not here
  integer(int64) :: limit = 0, blocks_held = 0, blocks_fetched = 0
  logical, allocatable :: is_held(:)                 ! block b takes room on the local device
  logical, allocatable :: is_waiting(:)              ! the region will be free when the running upload no longer needs it
  type(region_state), allocatable :: sent(:)         ! the state that the running upload saves, then the last one saved
  logical :: is_sending = .false., is_swept = .false.
  integer(int64), allocatable :: dropped(:)          ! objects that the table no longer needs
  integer(int64), allocatable :: fetched(:)          ! blocks that came back since the last sync

contains

  function place_of(r, block) result(b)              ! of a block of region r in lists over the whole disk
    integer, intent(in) :: r
    integer(int64), intent(in) :: block
    integer(int64) :: b
    b = int(r, int64)*region_blocks + block + 1
  end function place_of

  ! ------ Start

  subroutine open_layered(regions, local_bytes, is_done)         ! the local device is open. It is empty or has our journal
    integer, intent(in) :: regions
    integer(int64), intent(in) :: local_bytes
    logical, intent(out) :: is_done
    logical :: is_there
    limit = local_bytes/block_bytes
    blocks_held = 0
    call open_table(regions)
    call open_kept(int(regions, int64)*region_blocks, min(limit/4, held_limit))
    if (allocated(is_held)) deallocate (is_held, is_waiting, sent)
    if (allocated(dropped)) deallocate (dropped, fetched)
    allocate (is_held(int(regions, int64)*region_blocks), is_waiting(regions), source=.false.)
    allocate (sent(regions), dropped(0), fetched(0))
    is_sending = .false.
    is_swept = .false.
    is_done = limit >= 2*leaving_limit
    if (.not. is_done) return
    call load_table(is_there)
    if (.not. is_there) then
      is_done = is_device_empty()
      if (is_done) call begin_new(is_done)
    end if
    if (is_done) call count_held(is_done)            ! nothing goes before the store has told what stays
  end subroutine open_layered

  subroutine begin_new(is_done)        ! from the list of objects, or a new disk
    logical, intent(out) :: is_done
    integer :: r
    logical :: is_there
    integer(int64) :: b
    call read_list(sent, is_there, seen_writer, next_object, is_done)
    if (.not. is_done) return
    call random_number_64(writer)
    writer = ior(iand(writer, huge(writer)), 1_int64)
    if (is_there) then
      region = sent
      do r = 0, size(region) - 1
        do b = 0, (region(r + 1)%uploaded + block_bytes - 1)/block_bytes - 1
          is_remote(place_of(r, b)) = .true.
        end do
      end do
    end if
    call save_table(is_done)
  end subroutine begin_new

  subroutine count_held(is_done)       ! and frees again what came back without a note, or went without reaching the disk
    logical, intent(out) :: is_done
    integer :: r
    integer(int64) :: b, first
    is_done = .true.
    do r = 0, size(region) - 1
      first = -1                       ! of the blocks before b that shall take no room
      do b = 0, region_blocks - 1
        if (is_remote(place_of(r, b)) .or. b*block_bytes >= region(r + 1)%bound) then
          if (first == -1) first = b
          cycle
        end if
        if (first >= 0) call free_blocks(r, first, b - first, is_done)
        first = -1
        call hold_block(place_of(r, b))
        call enter_if_clean(place_of(r, b) - 1)
      end do
      if (first >= 0) call free_blocks(r, first, region_blocks - first, is_done)
    end do
  end subroutine count_held

  subroutine free_blocks(r, first, count, is_done)
    integer, intent(in) :: r
    integer(int64), intent(in) :: first, count
    logical, intent(inout) :: is_done
    logical :: is_free
    call device_free(r*part_bytes + first*block_bytes, count*block_bytes, is_free)
    is_done = is_done .and. is_free
  end subroutine free_blocks

  ! ------ Room on the local device

  subroutine take_room(blocks, is_there)             ! for more blocks. What goes has a checked copy among the objects
    integer(int64), intent(in) :: blocks
    logical, intent(out) :: is_there
    integer(int64) :: leaving(leaving_limit), b
    integer :: i, n
    logical :: is_done
    do
      is_there = blocks_held + blocks <= limit
      if (is_there) return
      n = 0
      is_done = .true.
      do while (n < leaving_limit)
        call next_to_go(b)
        if (b < 0) exit
        n = n + 1
        leaving(n) = b
        call note(note_remote, int(b/region_blocks), mod(b, int(region_blocks, int64)), 1_int64, 0_int64, is_done)
      end do
      if (n == 0) return
      if (is_done) call sync_notes(is_done)          ! first it has to be known that they are gone
      do i = 1, n
        b = leaving(i)
        if (.not. is_done) call enter_block(b)
        if (.not. is_done) cycle
        is_remote(b + 1) = .true.
        call let_go(b + 1)
        call free_blocks(int(b/region_blocks), mod(b, int(region_blocks, int64)), 1_int64, is_there)
      end do
      is_there = .false.
      if (.not. is_done) return
    end do
  end subroutine take_room

  subroutine let_go(place)
    integer(int64), intent(in) :: place
    if (is_held(place)) blocks_held = blocks_held - 1
    is_held(place) = .false.
  end subroutine let_go

  subroutine hold_block(place)
    integer(int64), intent(in) :: place
    if (.not. is_held(place)) blocks_held = blocks_held + 1
    is_held(place) = .true.
  end subroutine hold_block

  function layered_room() result(r)    ! bytes that can be written before an upload has to come
    integer(int64) :: r
    r = max(0_int64, (limit - most_held)*block_bytes - bytes_to_upload())
  end function layered_room

  function bytes_to_upload() result(r)
    integer(int64) :: r
    integer :: i
    call hold()
    r = 0
    do i = 1, size(region)
      r = r + region(i)%written - region(i)%uploaded
    end do
    call release()
  end function bytes_to_upload

  ! ------ Reading

  subroutine layered_read(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    call read_bytes(at, bytes, .true., is_done)
  end subroutine layered_read

  ! For a program with many readers and one lock for its store. From now on a read that would have to wait for a device fails and is
  ! noted, the local one too, as far as the system tells what it has in memory
  subroutine only_present(is_so)       ! with the lock of the program, like all of the store
    logical, intent(in) :: is_so
    shall_wait = .not. is_so
    if (is_so) missing%count = 0
  end subroutine only_present

  subroutine take_missing(parts)       ! with the lock of the program
    type(disk_parts), intent(out) :: parts
    parts = missing
    missing%count = 0
  end subroutine take_missing

  subroutine note_missing(at, length, is_far)        ! what does not fit is noted when it is read again
    integer(int64), intent(in) :: at
    integer, intent(in) :: length
    logical, intent(in) :: is_far      ! whole blocks come from there
    integer(int64) :: first, behind
    first = at
    behind = min(at + length, (at/part_bytes + 1)*part_bytes)
    if (is_far) first = at/block_bytes*block_bytes
    if (is_far) behind = min((at + length + block_bytes - 1)/block_bytes*block_bytes, (at/part_bytes + 1)*part_bytes)
    associate (n => missing%count)
      if (any(missing%at(:n) == first .and. missing%length(:n) >= behind - first) .or. n == size(missing%at)) return
      n = n + 1
      missing%at(n) = first
      missing%length(n) = int(behind - first)
      missing%is_far(n) = is_far
    end associate
  end subroutine note_missing

  subroutine fetch_part(at, length, is_done)         ! to the local device and into memory, without the lock of the program
    integer(int64), intent(in) :: at
    integer, intent(in) :: length
    logical, intent(out) :: is_done
    character(len=1), allocatable :: b(:)
    logical :: is_far
    allocate (b(length))
    call hold()
    is_far = any(is_remote(at/block_bytes + 1:(at + length - 1)/block_bytes + 1))
    call release()
    if (is_far) then
      call read_bytes(at, b, .false., is_done)
    else                               ! without any lock. If the blocks go or change meanwhile, the read that follows tells
      call device_read(at, b, is_done)
    end if
  end subroutine fetch_part

  subroutine read_bytes(at, bytes, is_use, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(in) :: is_use      ! by the store, so they count as used
    logical, intent(out) :: is_done
    integer(int64) :: done, first, blocks, now, b
    is_done = at >= 0 .and. at + size(bytes) <= size(region)*part_bytes
    done = 0
    do while (is_done .and. done < size(bytes))
      call hold()
      first = (at + done)/block_bytes
      call find_run(first, (at + size(bytes) - 1)/block_bytes, blocks)
      now = min(size(bytes) - done, (first + blocks)*block_bytes - at - done)
      if (is_remote(first + 1) .and. is_use .and. .not. shall_wait) then
        call release()
        call note_missing(at + done, int(size(bytes) - done), .true.)
        is_done = .false.
      else if (is_remote(first + 1)) then            ! gives the lock back
        call read_remote(first, blocks, at + done - first*block_bytes, bytes(done + 1:done + now), is_done)
      else
        if (shall_wait .or. .not. is_use) then
          call device_read(at + done, bytes(done + 1:done + now), is_done)
        else
          call device_read_at_hand(at + done, bytes(done + 1:done + now), is_done)
          if (.not. is_done) call note_missing(at + done, int(size(bytes) - done), .false.)
        end if
        do b = first, first + blocks - 1
          if (is_use .and. is_held(b + 1)) call use_block(b)
        end do
        call release()
      end if
      done = done + now
    end do
  end subroutine read_bytes

  subroutine find_run(first, last, blocks)           ! that are all local or all remote, in one region
    integer(int64), intent(in) :: first, last
    integer(int64), intent(out) :: blocks
    blocks = 1
    do while (first + blocks <= last)
      if (is_remote(first + blocks + 1) .neqv. is_remote(first + 1)) exit
      if (mod(first + blocks, int(region_blocks, int64)) == 0) exit
      if (is_remote(first + 1) .and. blocks == run_limit) exit
      blocks = blocks + 1
    end do
  end subroutine find_run

  subroutine read_remote(first, blocks, skip, bytes, is_done)
    integer(int64), intent(in) :: first, blocks, skip
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    character(len=1), allocatable :: b(:)
    type(region_state) :: s
    integer(int64) :: i
    integer :: r
    logical :: is_room
    r = int(first/region_blocks)
    s = region(r + 1)
    call release()
    allocate (b(blocks*block_bytes))
    call fetch(s, mod(first, int(region_blocks, int64))*block_bytes, b, is_done)
    if (.not. is_done) return
    do i = 1, size(bytes)
      bytes(i) = b(skip + i)
    end do
    call hold()
    is_room = region(r + 1)%version == s%version
    do i = first + 1, first + blocks
      is_room = is_room .and. is_remote(i)
    end do
    if (is_room) call take_room(blocks, is_room)     ! if all has to be uploaded first, it stays only in memory
    if (is_room) call device_write(first*block_bytes, b, is_room)
    if (is_room) call keep_fetched(first, blocks)
    call release()
  end subroutine read_remote

  subroutine keep_fetched(first, blocks)
    integer(int64), intent(in) :: first, blocks
    integer(int64) :: b
    blocks_fetched = blocks_fetched + blocks
    do b = first, first + blocks - 1
      is_remote(b + 1) = .false.
      call hold_block(b + 1)
      call enter_if_clean(b)
      fetched = [fetched, b]
    end do
  end subroutine keep_fetched

  subroutine enter_if_clean(b)
    integer(int64), intent(in) :: b
    integer :: r
    r = int(b/region_blocks)
    if (r > 1 .and. is_held(b + 1) .and. (b + 1)*block_bytes <= r*part_bytes + region(r + 1)%uploaded) call enter_block(b)
  end subroutine enter_if_clean

  subroutine fetch(s, at, bytes, is_done)            ! from the byte at of the region on. What was never uploaded is 0
    type(region_state), intent(in) :: s
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    integer(int64) :: first, behind, i
    integer :: j, answer
    is_done = .true.
    do i = max(1_int64, s%uploaded - at + 1), size(bytes)
      bytes(i) = achar(0)
    end do
    do j = 1, s%pieces
      first = max(at, s%start(j))
      behind = s%uploaded
      if (j < s%pieces) behind = s%start(j + 1)
      behind = min(behind, at + size(bytes))
      if (first >= behind) cycle
      call get_object(name_of(s%object(j)), first - s%start(j), bytes(first - at + 1:behind - at), answer)
      is_done = is_done .and. answer == object_there
    end do
  end subroutine fetch

  ! ------ Writing

  subroutine layered_write(at, bytes, is_done)       ! not done: no room, and nothing can be uploaded
    integer(int64), intent(in) :: at
    character(len=1), intent(in) :: bytes(:)
    logical, intent(out) :: is_done
    integer(int64) :: from, behind, b, more
    integer :: r
    logical :: is_room
    r = int(at/part_bytes)
    from = mod(at, part_bytes)
    behind = from + size(bytes)
    is_done = at >= 0 .and. r < size(region) .and. behind <= part_bytes
    if (is_done .and. r <= 1) is_done = behind <= block_bytes
    if (.not. is_done) return
    call hold()
    if (is_waiting(r + 1)) is_done = .false.
    if (is_done) call make_ready(r, from, behind, is_done)
    do while (is_done)
      more = 0
      do b = from/block_bytes, (behind - 1)/block_bytes
        if (.not. is_held(place_of(r, b))) more = more + 1
      end do
      call take_room(more, is_room)
      if (is_room) exit
      call wait_for_upload(is_done)
    end do
    if (is_done) call device_write(at, bytes, is_done)
    if (is_done) then
      do b = from/block_bytes, (behind - 1)/block_bytes
        call hold_block(place_of(r, b))
      end do
      region(r + 1)%written = max(region(r + 1)%written, behind)
    end if
    call release()
  end subroutine layered_write

  subroutine make_ready(r, from, behind, is_done)    ! what stands from there on is forgotten, also after a power cut
    integer, intent(in) :: r
    integer(int64), intent(in) :: from, behind
    logical, intent(inout) :: is_done
    integer(int64) :: bound
    associate (now => region(r + 1))
      if (r > 1 .and. from == 0 .and. now%bound > 0) call empty_region(r, is_done)
      if (r <= 1 .or. mod(from, block_bytes) /= 0) then
        if (is_done .and. is_remote(place_of(r, from/block_bytes))) call bring_back(r, from/block_bytes, is_done)
      end if
      if (from < now%written) now%version = now%version + 1
      if (is_done .and. from < now%uploaded) call forget_from(r, from, is_done)
      if (r > 1) now%written = min(now%written, from)
      if (behind <= now%bound .or. .not. is_done) return
      bound = behind
      if (r > 1) bound = min(part_bytes, (behind + bound_step - 1)/bound_step*bound_step)
      call note(note_bound, r, bound, 0_int64, 0_int64, is_done)
      call sync_notes(is_done)
      if (is_done) now%bound = bound
    end associate
  end subroutine make_ready

  subroutine bring_back(r, block, is_done)           ! its first bytes stay when the others are replaced
    integer, intent(in) :: r
    integer(int64), intent(in) :: block
    logical, intent(inout) :: is_done
    character(len=1) :: b(block_bytes)
    call fetch(region(r + 1), block*block_bytes, b, is_done)
    if (is_done) call take_room(1_int64, is_done)
    if (is_done) call device_write(r*part_bytes + block*block_bytes, b, is_done)
    if (is_done) call device_sync(is_done)
    call note(note_local, r, block, 1_int64, 0_int64, is_done)
    call sync_notes(is_done)
    if (.not. is_done) return
    is_remote(place_of(r, block)) = .false.
    call hold_block(place_of(r, block))
    call enter_if_clean(place_of(r, block) - 1)
  end subroutine bring_back

  subroutine forget_from(r, from, is_done)
    integer, intent(in) :: r
    integer(int64), intent(in) :: from
    logical, intent(inout) :: is_done
    integer(int64) :: b
    integer :: j
    if (size(fetched) > 0) call sync_all(is_done)    ! the note makes the block of this byte a local one, also what stands before it
    call note(note_cut, r, from, 0_int64, 0_int64, is_done)
    call sync_notes(is_done)
    if (.not. is_done) return
    do j = 1, region(r + 1)%pieces
      if (region(r + 1)%start(j) >= from) dropped = [dropped, region(r + 1)%object(j)]
    end do
    call cut_region(r, from)
    do b = from/block_bytes, region_blocks - 1
      call leave_block(place_of(r, b) - 1)
    end do
  end subroutine forget_from

  subroutine empty_region(r, is_done)
    integer, intent(in) :: r
    logical, intent(inout) :: is_done
    integer(int64) :: b
    call forget_from(r, 0_int64, is_done)
    if (.not. is_done) return
    region(r + 1)%version = region(r + 1)%version + 1
    call free_blocks(r, 0_int64, int(region_blocks, int64), is_done)
    do b = 0, region_blocks - 1
      call let_go(place_of(r, b))
    end do
  end subroutine empty_region

  subroutine layered_flush(is_done)
    logical, intent(out) :: is_done
    call hold()
    call sync_all(is_done)
    call release()
  end subroutine layered_flush

  subroutine sync_all(is_done)
    logical, intent(out) :: is_done
    integer(int64) :: i, b
    integer :: r
    logical :: is_urgent
    call device_sync(is_done)
    if (.not. is_done) return
    is_urgent = .false.
    do i = 1, size(fetched)            ! a power cut before the next sync only means that they are fetched once more
      b = fetched(i)
      if (.not. is_held(b + 1) .or. is_remote(b + 1)) cycle
      r = int(b/region_blocks)
      call note(note_local, r, mod(b, int(region_blocks, int64)), 1_int64, 0_int64, is_done)
      if ((b + 1)*block_bytes > r*part_bytes + region(r + 1)%uploaded) is_urgent = .true.        ! but here writing goes on
    end do
    fetched = fetched(1:0)
    if (is_urgent) call sync_notes(is_done)
    call shorten_journal(is_done)
  end subroutine sync_all

  subroutine layered_free(address)     ! nothing needs the region that begins there any more
    integer(int64), intent(in) :: address
    integer :: r
    logical :: is_done
    r = int(address/part_bytes)
    if (r <= 1) return
    call hold()
    is_done = .true.
    if (is_sending .and. sent(r + 1)%written > 0) is_waiting(r + 1) = .true.
    if (.not. is_waiting(r + 1) .and. region(r + 1)%bound > 0) call empty_region(r, is_done)
    call release()
  end subroutine layered_free

  function is_layered_ready(address) result(is_ready)            ! for new content
    integer(int64), intent(in) :: address
    logical :: is_ready
    call hold()
    is_ready = .not. is_waiting(int(address/part_bytes) + 1)
    call release()
  end function is_layered_ready

end module layered_disk
