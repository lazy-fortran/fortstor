! Where each part of a disk lies that is kept as objects on a slow device, and in part on a fast local one. Every change of this is
! a note in a journal on the local device. The notes are read again at the start, up to the first one that is not whole.
module layer_table
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number
  use local_device, only: read_journal, append_journal, sync_journal, replace_journal
  implicit none
  private
  public :: region_state, part_bytes, block_bytes, region_blocks, piece_limit, region, is_remote, writer, next_object, &
            seen_writer, open_table, load_table, save_table, note, sync_notes, shorten_journal, cut_region, add_piece, note_cut, &
            note_bound, note_piece, note_remote, note_local, note_upload

  integer(int64), parameter :: part_bytes = 67108864_int64, block_bytes = 65536_int64      ! of a region, of a block
  integer, parameter :: region_blocks = 1024, piece_limit = 24, note_bytes = 48
  integer(int64), parameter :: long_journal = 16777216_int64
  integer, parameter :: note_head = 1, note_cut = 2, note_bound = 3, note_piece = 4, note_remote = 5, &
                        note_local = 6, note_upload = 7

  type :: region_state
    integer(int64) :: written = 0      ! bytes from its start. After a restart it may be too large, up to bound
    integer(int64) :: bound = 0        ! no write went beyond it
    integer(int64) :: uploaded = 0     ! bytes that objects hold
    integer(int64) :: version = 0      ! counts the times that bytes were replaced. Not kept
    integer :: pieces = 0              ! piece i begins at start(i) and ends where the next one begins, or at uploaded
    integer(int64) :: start(piece_limit) = 0, object(piece_limit) = 0
  end type region_state

  type(region_state), allocatable :: region(:)       ! region r of the disk has the place r + 1
  logical, allocatable :: is_remote(:)               ! block b, counted over the whole disk, has the place b + 1
  integer(int64) :: writer = 0         ! random number of this local device
  integer(int64) :: seen_writer = 0    ! that wrote the list of objects we rely on. 0: there was none
  integer(int64) :: next_object = 1, journal_length = 0

contains

  subroutine open_table(regions)       ! an empty one
    integer, intent(in) :: regions
    if (allocated(region)) deallocate (region, is_remote)
    allocate (region(regions), is_remote(int(regions, int64)*region_blocks))
    is_remote = .false.
    seen_writer = 0
    next_object = 1
    journal_length = 0
  end subroutine open_table

  ! ------ Notes

  function check_of(b, at, place) result(r)          ! at: before the note in b, place: before it in the journal
    character(len=1), intent(in) :: b(:)
    integer, intent(in) :: at
    integer(int64), intent(in) :: place
    integer(int64) :: r
    integer :: i
    r = ieor(7046029254386353131_int64, place)
    do i = 1, note_bytes - 8, 8
      r = ieor(ishftc(r, 23), number_at(b, at + i))
      r = ieor(r, ishft(r, -29))
      r = ieor(r, ishft(r, 17))
    end do
  end function check_of

  subroutine put_note(b, at, place, kind, r, first, second, third)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at, kind, r
    integer(int64), intent(in) :: place, first, second, third
    call put_number(b, at + 1, int(kind, int64))
    call put_number(b, at + 9, int(r, int64))
    call put_number(b, at + 17, first)
    call put_number(b, at + 25, second)
    call put_number(b, at + 33, third)
    call put_number(b, at + 41, check_of(b, at, place))
  end subroutine put_note

  subroutine note(kind, r, first, second, third, is_done)        ! survives a power cut only after sync_notes
    integer, intent(in) :: kind, r
    integer(int64), intent(in) :: first, second, third
    logical, intent(inout) :: is_done
    character(len=1) :: b(note_bytes)
    if (.not. is_done) return
    call put_note(b, 0, journal_length, kind, r, first, second, third)
    call append_journal(journal_length, b, is_done)
    if (is_done) journal_length = journal_length + note_bytes
  end subroutine note

  subroutine sync_notes(is_done)
    logical, intent(inout) :: is_done
    if (is_done) call sync_journal(is_done)
  end subroutine sync_notes

  subroutine shorten_journal(is_done)  ! only when the table says the same as the notes, and the local device has been synced
    logical, intent(inout) :: is_done
    if (is_done .and. journal_length > long_journal + 8*table_bytes()) call save_table(is_done)
  end subroutine shorten_journal

  function table_bytes() result(r)     ! about
    integer(int64) :: r
    integer :: i
    r = 0
    do i = 1, size(region)
      if (region(i)%bound > 0) r = r + (4 + region(i)%pieces)*note_bytes
    end do
  end function table_bytes

  ! ------ What the notes mean

  subroutine cut_region(r, at)         ! what stood from the byte at on will be replaced
    integer, intent(in) :: r
    integer(int64), intent(in) :: at
    integer(int64) :: b
    associate (now => region(r + 1))
      do while (now%pieces > 0)
        if (now%start(now%pieces) < at) exit
        now%pieces = now%pieces - 1
      end do
      now%uploaded = min(now%uploaded, at)
      if (r > 1) now%written = min(now%written, at)
      if (r > 1 .and. at == 0) now%bound = 0         ! regions 0 and 1 are not written from their start on, see layered_disk
    end associate
    do b = at/block_bytes, region_blocks - 1
      is_remote(int(r, int64)*region_blocks + b + 1) = .false.
    end do
  end subroutine cut_region

  subroutine add_piece(s, start, object, behind)     ! instead of what stood from start on
    type(region_state), intent(inout) :: s
    integer(int64), intent(in) :: start, object, behind
    do while (s%pieces > 0)
      if (s%start(s%pieces) < start) exit
      s%pieces = s%pieces - 1
    end do
    s%pieces = s%pieces + 1
    s%start(s%pieces) = start
    s%object(s%pieces) = object
    s%uploaded = behind
  end subroutine add_piece

  subroutine follow(kind, r, first, second, third)
    integer, intent(in) :: kind, r
    integer(int64), intent(in) :: first, second, third
    integer(int64) :: b
    select case (kind)
    case (note_head)
      writer = first
    case (note_cut)
      call cut_region(r, first)
    case (note_bound)
      region(r + 1)%bound = max(region(r + 1)%bound, first)
    case (note_piece)
      call add_piece(region(r + 1), first, second, third)
      region(r + 1)%bound = max(region(r + 1)%bound, third)
      next_object = max(next_object, iand(second, 1099511627775_int64) + 1)
    case (note_remote, note_local)
      do b = first, first + second - 1
        is_remote(int(r, int64)*region_blocks + b + 1) = kind == note_remote
      end do
    case (note_upload)
      next_object = max(next_object, first)
      seen_writer = second
    end select
  end subroutine follow

  ! ------ The whole table

  subroutine load_table(is_there)      ! not there: no journal, or not one of a disk with so many regions
    logical, intent(out) :: is_there
    character(len=1), allocatable :: b(:)
    integer :: at, i
    call read_journal(b, is_there)
    if (is_there) is_there = size(b) >= note_bytes
    if (is_there) is_there = number_at(b, 1) == note_head .and. number_at(b, 41) == check_of(b, 0, 0_int64)
    if (is_there) is_there = number_at(b, 25) <= size(region)
    if (.not. is_there) return
    at = 0
    do while (at + note_bytes <= size(b))
      if (number_at(b, at + 41) /= check_of(b, at, int(at, int64))) exit
      call follow(int(number_at(b, at + 1)), int(number_at(b, at + 9)), number_at(b, at + 17), number_at(b, at + 25), &
                  number_at(b, at + 33))
      at = at + note_bytes
    end do
    journal_length = at
    do i = 1, size(region)
      region(i)%written = region(i)%bound
    end do
  end subroutine load_table

  subroutine save_table(is_done)       ! a new journal takes the place of the old one as a whole
    logical, intent(out) :: is_done
    character(len=1), allocatable :: b(:)
    integer :: at, i, j
    allocate (b(note_bytes*1024))
    at = 0
    call add(note_head, 0, writer, int(size(region), int64), 0_int64)
    call add(note_upload, 0, next_object, seen_writer, 0_int64)
    do i = 1, size(region)
      if (region(i)%bound == 0) cycle
      call add(note_bound, i - 1, region(i)%bound, 0_int64, 0_int64)
      do j = 1, region(i)%pieces
        call add(note_piece, i - 1, region(i)%start(j), region(i)%object(j), end_of_piece(region(i), j))
      end do
      call add_remote(i - 1)
    end do
    call replace_journal(b(1:at), is_done)
    if (is_done) journal_length = at

  contains

    subroutine add(kind, r, first, second, third)
      integer, intent(in) :: kind, r
      integer(int64), intent(in) :: first, second, third
      if (at + note_bytes > size(b)) b = [b, b]
      call put_note(b, at, int(at, int64), kind, r, first, second, third)
      at = at + note_bytes
    end subroutine add

    subroutine add_remote(r)           ! one note for each run of blocks
      integer, intent(in) :: r
      integer(int64) :: base, block, first
      base = int(r, int64)*region_blocks
      first = -1
      do block = 0, region_blocks
        if (block < region_blocks) then
          if (is_remote(base + block + 1)) then
            if (first == -1) first = block
            cycle
          end if
        end if
        if (first >= 0) call add(note_remote, r, first, block - first, 0_int64)
        first = -1
      end do
    end subroutine add_remote
  end subroutine save_table

  function end_of_piece(s, j) result(r)
    type(region_state), intent(in) :: s
    integer, intent(in) :: j
    integer(int64) :: r
    r = s%uploaded
    if (j < s%pieces) r = s%start(j + 1)
  end function end_of_piece
end module layer_table
