! Values under the hash of their bytes. New ones gather in memory until a pack is full, then the index knows them. A value above
! 1 MiB is a list of pieces that are cut where the content says so, thus a change moves only the borders near it. See FORMAT.md.
module values
  use, intrinsic :: iso_fortran_env, only: int64
  use hashes, only: hash_state, start_hash, add_to_hash
  use store_disk, only: disk_bytes, read_ahead, give_back
  use blocks, only: place_of_part, keep_part
  use byte_numbers, only: number_at, put_number, get_hash, finish_hash, copy_part, clear_part
  use envelopes, only: kind_pack
  use packs, only: p, add_pack, read_pack, records_number, set_records, goal_of
  use frames, only: frame_size, put_frame, read_frame
  use writing, only: write_envelope, trouble, trouble_full, trouble_damage, change_number
  use sorted_runs, only: index_table, make_index_table, clear_index_table, add_entry, find_entry, is_index_full, &
                         double_memory, entry_size
  use index_files, only: index_block
  use processor_ffi, only: can_seal, find_border
  use merges, only: flush_entries
  implicit none
  private
  public :: value_place, find_value, has_value, value_size, read_value, read_record, put_value, put_node, put_record, start_value, &
            add_to_value, end_value, kind_bytes, kind_pieces
  ! For the store
  public :: open_values, forget_values, write_pack, add_pack_values, read_tables_ahead, tables_limit, open_pack_table, &
            read_pack_entry, pack_entry, enter_place, move_value, forget_known, waiting, waiting_count, logged_waiting, &
            content, pack_room, largest_pack, bytes_waiting, values_index, is_large, may_write, is_replay, logged_limit, &
            new_packs, new_pack, new_pack_limit

  integer, parameter :: kind_bytes = 1, kind_pieces = 2
  integer, parameter :: largest_record = 1048576, least_piece = 262144, largest_piece = 4194304
  integer, parameter :: pack_room = 8388608          ! records of a pack
  integer, parameter :: pack_entry = 48, waiting_limit = 65536
  integer, parameter :: table_end = 24, head_room = 65536        ! for the heads of the frames
  integer, parameter :: largest_pack = pack_room + head_room + waiting_limit*pack_entry + table_end
  ! The log behind a start record tells at most index_memory values, so that opening is quick. Half of it makes a new one due
  integer, parameter :: index_memory = 262144, logged_limit = 131072
  integer, parameter :: new_pack_limit = 1000

  type :: value_place
    integer :: kind                    ! 0: there is no such value
    integer :: pack                    ! 0: it is among the content in memory
    integer :: frame                   ! its position in the content of the pack
    integer :: position, size          ! of the record in the frame, or in memory
  end type value_place

  type :: waiting_value                ! for a pack
    character(len=1) :: hash(32)
    integer :: kind, position, size
    integer :: frame, inner            ! position of the frame in the pack, and of the record in it
    integer :: next                    ! with the same slot
    logical :: is_node                 ! of a map. It goes to another pack than values
  end type waiting_value
  type(waiting_value), allocatable :: waiting(:)
  integer, allocatable :: slot(:)      ! first value with this start of the hash
  integer :: waiting_count = 0, bytes_waiting = 0
  integer :: logged_waiting = 0        ! so many of them stand in the log
  character(len=1), allocatable :: content(:)        ! records of the next pack
  character(len=1), allocatable :: packed(:)         ! the pack as it is written

  type(index_table) :: values_index
  logical :: is_large = .false.        ! the change that is being made is too large for the log
  logical :: may_write = .true.        ! while the store opens nothing is written
  logical :: is_replay = .false.       ! values come from the log, which has none that was known before
  integer, parameter :: tables_limit = 256           ! that are read at the same time
  integer(int64) :: table_at(2*tables_limit), table_length(2*tables_limit)
  integer :: new_pack(new_pack_limit), new_packs = 0             ! those that the log does not know

  integer, parameter :: known_slots = 4096           ! values that were looked for last
  character(len=1), allocatable :: known_hash(:)
  type(value_place) :: known(known_slots)

  integer, parameter :: large = 262144               ! bytes that are worth giving back
  character(len=1), allocatable :: piece(:)          ! of the value that is being added
  character(len=1), allocatable :: rest(:)
  character(len=1), allocatable :: list(:)           ! of its pieces
  integer :: piece_length, list_length, checked
  integer(int64) :: cut(2)             ! the sum h of the format, and how many bytes the last search took
  logical :: is_cut
  type(hash_state) :: whole
  integer(int64) :: gear(256)          ! t of the format
  logical :: has_search                ! the processor looks for borders

  integer, parameter :: list_slots = 8, list_limit = 16384
  character(len=1) :: listed_hash(32*list_slots)     ! values whose lists are known
  integer :: listed_count(list_slots) = [0, 0, 0, 0, 0, 0, 0, 0], next_listed = 1
  character(len=1), allocatable :: part_hash(:)
  integer(int64), allocatable :: part_end(:)

contains

  subroutine open_values()
    character(len=1) :: b(1), hash(32)
    integer :: i, blocks, files
    integer(int64) :: filter
    if (.not. allocated(waiting)) then
      allocate (waiting(waiting_limit), slot(waiting_limit), content(largest_pack), packed(largest_pack))
      allocate (known_hash(32*known_slots))
      allocate (piece(largest_piece), rest(largest_piece), list(40*list_limit))
      allocate (part_hash(32*list_slots*list_limit), part_end(list_slots*list_limit))
      blocks = int(min(64880640_int64, max(1048576_int64, disk_bytes()/262144))/index_block)       ! of entries in a file
      files = int(min(16384_int64, 256 + disk_bytes()/(int(blocks, int64)*index_block)))
      filter = min(67108864_int64, disk_bytes()/1024)            ! bytes in memory
      filter = 1 + filter/(int(blocks, int64)*(index_block/entry_size))                            ! files
      has_search = can_seal() == 1
      call make_index_table(values_index, index_memory, blocks, files, int(filter))
      do i = 0, 255
        b(1) = achar(i)
        call get_hash(b, hash)
        gear(i + 1) = number_at(hash, 1)
      end do
    end if
    call clear_index_table(values_index)
    call forget_values()
    call forget_known()
    is_large = .false.
    may_write = .true.
    new_packs = 0
  end subroutine open_values

  subroutine forget_values()           ! those that wait
    integer :: i
    do i = 1, waiting_limit
      slot(i) = 0
    end do
    waiting_count = 0
    bytes_waiting = 0
    logged_waiting = 0
  end subroutine forget_values

  subroutine forget_known()            ! where values stand
    integer :: i
    do i = 1, known_slots
      known(i)%kind = 0
    end do
    do i = 1, list_slots
      listed_count(i) = 0
    end do
  end subroutine forget_known

  ! ------ Finding

  function is_same(a, at, hash) result(r)            ! the 32 bytes behind a(at)
    character(len=1), intent(in) :: a(:), hash(:)
    integer, intent(in) :: at
    logical :: r
    integer :: i
    r = .true.
    do i = 1, 25, 8
      r = r .and. number_at(a, at + i) == number_at(hash, i)
    end do
  end function is_same

  function slot_of(hash, count) result(r)            ! count is a power of 2
    character(len=1), intent(in) :: hash(:)
    integer, intent(in) :: count
    integer :: r
    r = int(iand(number_at(hash, 25), int(count - 1, int64))) + 1
  end function slot_of

  ! The place of a record in a pack as one number: size in 26 bits, position in the frame / 8 in 13, position of the frame / 8 in 23
  function place_number(place) result(r)
    type(value_place), intent(in) :: place
    integer(int64) :: r
    r = ior(int(place%size, int64), ishft(int(place%position/8, int64), 26))
    r = ior(r, ishft(int(place%frame/8, int64), 39))
  end function place_number

  subroutine set_place(place, number)
    type(value_place), intent(inout) :: place
    integer(int64), intent(in) :: number
    place%size = int(iand(number, 67108863_int64))
    place%position = 8*int(iand(ishft(number, -26), 8191_int64))
    place%frame = 8*int(iand(ishft(number, -39), 8388607_int64))
  end subroutine set_place

  subroutine find_value(hash, place, is_done)        ! is_done is false if a damaged index file could know it
    character(len=1), intent(in) :: hash(:)
    type(value_place), intent(out) :: place
    logical, intent(out) :: is_done
    integer :: n
    integer(int64) :: a, b
    is_done = .true.
    n = slot(slot_of(hash, waiting_limit))
    do while (n /= 0)
      if (is_same(waiting(n)%hash, 0, hash)) exit
      n = waiting(n)%next
    end do
    if (n > 0) then
      place%kind = waiting(n)%kind
      place%pack = 0
      place%frame = 0
      place%position = waiting(n)%position
      place%size = waiting(n)%size
      return
    end if
    n = slot_of(hash, known_slots)
    place = known(n)
    if (place%kind /= 0 .and. is_same(known_hash, 32*n - 32, hash)) return
    call find_entry(values_index, number_at(hash, 1), number_at(hash, 9), number_at(hash, 17), a, b, is_done)
    place%kind = int(iand(a, 7_int64))
    place%pack = int(ishft(a, -3))
    call set_place(place, b)
    if (place%kind == 0) return
    known(n) = place
    call copy_part(hash, 1, known_hash, 32*n - 31, 32)
  end subroutine find_value

  function has_value(hash) result(r)   ! and nothing damaged is on the way to it
    character(len=1), intent(in) :: hash(:)
    logical :: r
    type(value_place) :: place
    logical :: is_done
    call find_value(hash, place, is_done)
    r = is_done .and. place%kind /= 0
  end function has_value

  subroutine enter_place(hash, place)  ! into the index. kind 0: the value is gone
    character(len=1), intent(in) :: hash(:)
    type(value_place), intent(in) :: place
    logical :: is_done
    integer :: n
    if (may_write .and. values_index%count >= index_memory) then
      call flush_entries(values_index, is_done)
      if (.not. is_done .and. trouble == 0) trouble = trouble_damage
      if (trouble /= 0) return
      is_large = .true.
    end if
    if (is_index_full(values_index)) call double_memory(values_index)      ! while the store opens
    call add_entry(values_index, number_at(hash, 1), number_at(hash, 9), number_at(hash, 17), &
                   ior(ishft(int(place%pack, int64), 3), int(place%kind, int64)), &
                   place_number(place))
    n = slot_of(hash, known_slots)
    if (is_same(known_hash, 32*n - 32, hash)) known(n)%kind = 0
  end subroutine enter_place

  ! ------ Reading

  subroutine read_record(place, at, bytes, is_done)  ! a list of pieces is not followed
    type(value_place), intent(in) :: place
    integer, intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = place%kind /= 0 .and. at >= 0 .and. at <= place%size - size(bytes)
    if (.not. is_done .or. size(bytes) == 0) return
    if (place%pack == 0) then
      call copy_part(content, place%position + at + 1, bytes, 1, size(bytes))
    else
      call read_frame(place%pack, place%frame, place%position + at, place%position + place%size, bytes, is_done)
    end if
  end subroutine read_record

  subroutine get_list(hash, place, s, is_done)       ! s: where its pieces are known
    character(len=1), intent(in) :: hash(:)
    type(value_place), intent(in) :: place
    integer, intent(out) :: s
    logical, intent(out) :: is_done
    character(len=1) :: line(4000)
    integer :: i, count, at, now
    integer(int64) :: sum
    is_done = .true.
    do i = 1, list_slots
      s = i
      if (listed_count(s) > 0 .and. is_same(listed_hash, 32*s - 32, hash)) return
    end do
    s = next_listed
    next_listed = mod(next_listed, list_slots) + 1
    listed_count(s) = 0
    count = place%size/40
    is_done = count <= list_limit .and. count > 0
    sum = 0
    do i = 0, count - 1
      if (.not. is_done) return
      at = 40*mod(i, 100)
      now = min(4000, place%size - 40*i)
      if (at == 0) call read_record(place, 40*i, line(1:now), is_done)
      if (.not. is_done) return
      call copy_part(line, at + 1, part_hash, 32*((s - 1)*list_limit + i) + 1, 32)
      is_done = number_at(line, at + 33) > 0 .and. number_at(line, at + 33) <= largest_piece
      sum = sum + number_at(line, at + 33)
      part_end((s - 1)*list_limit + i + 1) = sum
    end do
    if (.not. is_done) return
    listed_count(s) = count
    call copy_part(hash, 1, listed_hash, 32*s - 31, 32)
  end subroutine get_list

  function value_size(hash) result(r)  ! -1 if there is none or it cannot be read
    character(len=1), intent(in) :: hash(:)
    integer(int64) :: r
    type(value_place) :: place
    integer :: s
    logical :: is_done
    r = -1
    call find_value(hash, place, is_done)
    if (.not. is_done .or. place%kind == 0) return
    if (place%kind == kind_bytes) r = place%size
    if (place%kind == kind_bytes) return
    call get_list(hash, place, s, is_done)
    if (is_done) r = part_end((s - 1)*list_limit + listed_count(s))
  end function value_size

  ! Bytes of a value from the position on, which counts from 0
  subroutine read_value(hash, position, bytes, is_done)
    character(len=1), intent(in) :: hash(:)
    integer(int64), intent(in) :: position
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    type(value_place) :: place, part
    integer :: s, bottom, top, middle, base, done, now
    integer(int64) :: first, at
    call find_value(hash, place, is_done)
    is_done = is_done .and. place%kind /= 0 .and. position >= 0
    if (.not. is_done .or. size(bytes) == 0) return
    if (place%kind == kind_bytes) then
      is_done = position <= place%size
      if (is_done) call read_record(place, int(position), bytes, is_done)
      return
    end if
    call get_list(hash, place, s, is_done)
    if (.not. is_done) return
    base = (s - 1)*list_limit
    is_done = position <= part_end(base + listed_count(s)) - size(bytes)
    bottom = 1                                       ! the first piece that ends behind the position
    top = listed_count(s)
    do while (bottom < top)
      middle = (bottom + top)/2
      if (part_end(base + middle) > position) top = middle
      if (part_end(base + middle) <= position) bottom = middle + 1
    end do
    done = 0
    do while (is_done .and. done < size(bytes))
      first = 0
      if (bottom > 1) first = part_end(base + bottom - 1)
      at = position + done - first
      now = int(min(int(size(bytes) - done, int64), part_end(base + bottom) - first - at))
      call find_value(part_hash(32*(base + bottom) - 31:32*(base + bottom)), part, is_done)
      if (is_done) call read_record(part, int(at), bytes(done + 1:done + now), is_done)
      done = done + now
      bottom = bottom + 1
    end do
  end subroutine read_value

  ! ------ Adding

  subroutine put_record(kind, bytes, hash)
    integer, intent(in) :: kind
    character(len=1), intent(in) :: bytes(:), hash(:)
    call put_waiting(kind, .false., bytes, hash)
  end subroutine put_record

  subroutine put_waiting(kind, is_node, bytes, hash)
    integer, intent(in) :: kind
    logical, intent(in) :: is_node
    character(len=1), intent(in) :: bytes(:), hash(:)
    if (trouble /= 0) return
    if (.not. is_replay) then
      if (has_value(hash)) return
    end if
    call make_room(size(bytes))
    if (trouble /= 0) return
    call add_waiting(kind, is_node, size(bytes), hash)
    call copy_part(bytes, 1, content, waiting(waiting_count)%position + 1, size(bytes))
  end subroutine put_waiting

  subroutine make_room(length)
    integer, intent(in) :: length
    if (bytes_waiting + (length + 7)/8*8 > pack_room .or. waiting_count == waiting_limit) call write_pack()
  end subroutine make_room

  subroutine add_waiting(kind, is_node, length, hash)          ! its bytes are to be copied to its position
    integer, intent(in) :: kind, length
    logical, intent(in) :: is_node
    character(len=1), intent(in) :: hash(:)
    integer :: s, behind
    waiting_count = waiting_count + 1
    waiting(waiting_count)%kind = kind
    waiting(waiting_count)%is_node = is_node
    waiting(waiting_count)%position = bytes_waiting
    waiting(waiting_count)%size = length
    call copy_part(hash, 1, waiting(waiting_count)%hash, 1, 32)
    s = slot_of(hash, waiting_limit)
    waiting(waiting_count)%next = slot(s)
    slot(s) = waiting_count
    behind = bytes_waiting + (length + 7)/8*8
    call clear_part(content, bytes_waiting + length + 1, behind)
    bytes_waiting = behind
  end subroutine add_waiting

  subroutine put_value(bytes, hash)    ! at most 1 MiB. It is stored if there is no trouble
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: hash(:)
    call get_hash(bytes, hash)
    call put_record(kind_bytes, bytes, hash)
  end subroutine put_value

  subroutine put_node(bytes, hash)     ! a value that only a map or a list of maps leads to, so it lives no longer than they do
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: hash(:)
    call get_hash(bytes, hash)
    call put_waiting(kind_bytes, .true., bytes, hash)
  end subroutine put_node

  ! A value of any size: start_value, its bytes in parts, end_value
  subroutine start_value(length)
    integer(int64), intent(in) :: length
    is_cut = length > largest_record
    piece_length = 0
    list_length = 0
    checked = 0
    cut(1) = 0
    call start_hash(whole)
  end subroutine start_value

  subroutine add_to_value(bytes)
    character(len=1), intent(in) :: bytes(:)
    integer :: done, now
    call add_to_hash(whole, bytes)
    done = 0
    do while (done < size(bytes))
      now = min(size(bytes) - done, largest_piece - piece_length)
      call copy_part(bytes, done + 1, piece, piece_length + 1, now)
      piece_length = piece_length + now
      done = done + now
      if (is_cut) call cut_pieces()
    end do
  end subroutine add_to_value

  subroutine cut_pieces()              ! as many as end in what there is
    do
      if (checked == 0) checked = least_piece - 64   ! the bytes before leave no trace in the sum when a border is possible
      do while (checked < piece_length)
        if (has_search) then
          call find_border(gear, cut, piece(checked + 1:piece_length))
        else
          call find_border_simply(piece(checked + 1:piece_length))
        end if
        checked = checked + int(cut(2))
        if (checked >= least_piece .and. ishft(cut(1), -44) == 0 .or. checked == largest_piece) exit
      end do
      if (checked < least_piece .or. ishft(cut(1), -44) /= 0 .and. checked < largest_piece) return
      call end_piece(checked)
    end do
  end subroutine cut_pieces

  subroutine find_border_simply(bytes)               ! find_border of processor_ffi.f90, in halves so that no sum overflows
    character(len=1), intent(in) :: bytes(:)
    integer(int64), parameter :: half = 4294967295_int64
    integer(int64) :: high, low
    integer :: i, c
    high = ishft(cut(1), -32)
    low = iand(cut(1), half)
    do i = 1, size(bytes)
      c = ichar(bytes(i)) + 1
      low = 2*low + iand(gear(c), half)
      high = iand(2*high + ishft(gear(c), -32) + ishft(low, -32), half)
      low = iand(low, half)
      cut(2) = i
      if (high < 4096) exit
    end do
    cut(1) = ior(ishft(high, 32), low)
  end subroutine find_border_simply

  subroutine end_piece(length)         ! the rest becomes the start of the next one
    integer, intent(in) :: length
    character(len=1) :: hash(32)
    call put_value(piece(1:length), hash)
    if (list_length + 40 > size(list)) trouble = trouble_full
    if (trouble /= 0) list_length = 0
    call copy_part(hash, 1, list, list_length + 1, 32)
    call put_number(list, list_length + 33, int(length, int64))
    list_length = list_length + 40
    call copy_part(piece, length + 1, rest, 1, piece_length - length)
    call copy_part(rest, 1, piece, 1, piece_length - length)
    piece_length = piece_length - length
    checked = 0
    cut(1) = 0
  end subroutine end_piece

  subroutine end_value(hash, is_done)
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    call finish_hash(whole, hash)
    if (is_cut .and. piece_length > 0) call end_piece(piece_length)
    if (is_cut) call put_record(kind_pieces, list(1:list_length), hash)
    if (.not. is_cut) call put_record(kind_bytes, piece(1:piece_length), hash)
    is_done = trouble == 0
    if (piece_length > large) call give_back(piece)
    piece_length = 0
  end subroutine end_value

  subroutine move_value(hash, place, is_node, is_done)         ! into the next pack
    character(len=1), intent(in) :: hash(:)
    type(value_place), intent(in) :: place
    logical, intent(in) :: is_node
    logical, intent(out) :: is_done
    call read_record(place, 0, piece(1:place%size), is_done)
    if (.not. is_done) return
    call make_room(place%size)
    is_done = trouble == 0
    if (.not. is_done) return
    call add_waiting(place%kind, is_node, place%size, hash)
    call copy_part(piece, 1, content, waiting(waiting_count)%position + 1, place%size)
  end subroutine move_value

  ! ------ Packs

  subroutine put_frames(is_node, at, count, bytes)   ! those that wait and are nodes or not, into packed. at: their end
    logical, intent(in) :: is_node
    integer, intent(out) :: at, count, bytes
    integer :: i, k, first, start, behind
    logical :: is_last
    at = 0
    count = 0
    bytes = 0
    first = 0
    do i = 1, waiting_count
      if (waiting(i)%is_node .neqv. is_node) cycle
      if (first == 0) first = i
      start = waiting(first)%position
      behind = waiting(i)%position + (waiting(i)%size + 7)/8*8
      is_last = i == waiting_count
      if (.not. is_last) is_last = waiting(i + 1)%is_node .neqv. is_node
      if (behind - start < frame_size .and. .not. is_last) cycle
      do k = first, i
        waiting(k)%frame = at
        waiting(k)%inner = waiting(k)%position - start
      end do
      call put_frame(content(start + 1:behind), packed, at)
      count = count + i - first + 1
      bytes = bytes + behind - start
      first = 0
    end do
  end subroutine put_frames

  subroutine get_new_place(i, place)   ! of a value that waited
    integer, intent(in) :: i
    type(value_place), intent(out) :: place
    place%kind = waiting(i)%kind
    place%pack = 0
    place%frame = waiting(i)%frame
    place%position = waiting(i)%inner
    place%size = waiting(i)%size
  end subroutine get_new_place

  subroutine write_pack()              ! all that wait, in one pack with values and one with nodes
    if (waiting_count == 0) return
    call write_one_pack(.false.)
    call write_one_pack(.true.)
    if (trouble /= 0) return
    call forget_values()
    call give_back(content)
    call give_back(packed)
    call give_back(rest)
  end subroutine write_pack

  subroutine write_one_pack(is_node)   ! none if nothing waits for it
    logical, intent(in) :: is_node
    character(len=1) :: hash(32), check(32)
    type(value_place) :: place
    integer(int64) :: address
    integer :: i, at, n, count, bytes, table
    if (trouble /= 0) return
    call put_frames(is_node, at, count, bytes)
    if (count == 0) return
    table = at
    do i = 1, waiting_count
      if (waiting(i)%is_node .neqv. is_node) cycle
      call get_new_place(i, place)
      call copy_part(waiting(i)%hash, 1, packed, at + 1, 32)
      call put_number(packed, at + 33, int(place%kind, int64))
      call put_number(packed, at + 41, place_number(place))
      at = at + pack_entry
    end do
    call put_number(packed, at + 1, change_number)               ! recovery takes the latest of several copies
    call put_number(packed, at + 9, records_number(bytes, is_node))
    call put_number(packed, at + 17, int(count, int64))
    address = -1
    call write_envelope(goal_of(is_node), kind_pack, packed(1:at + table_end), address, hash, check)
    if (trouble /= 0) return
    call add_pack(address, at + table_end, records_number(bytes, is_node), hash, n)
    if (n == 0) trouble = trouble_full
    if (n == 0) return
    call keep_part(address, p(n)%size, table)
    if (new_packs == new_pack_limit) then
      is_large = .true.
    else
      new_packs = new_packs + 1
      new_pack(new_packs) = n
    end if
    do i = 1, waiting_count
      if (waiting(i)%is_node .neqv. is_node) cycle
      call get_new_place(i, place)
      place%pack = n
      call enter_place(waiting(i)%hash, place)
      if (trouble /= 0) return
    end do
  end subroutine write_one_pack

  subroutine open_pack_table(n, count, at, written, is_done)     ! its entries begin at this position
    integer, intent(in) :: n
    integer, intent(out) :: count, at
    integer(int64), intent(out) :: written           ! number of the last change before the pack
    logical, intent(out) :: is_done
    character(len=1) :: line(table_end)
    integer(int64) :: number
    count = 0
    at = 0
    written = 0
    is_done = p(n)%size >= table_end
    if (is_done) call read_pack(n, p(n)%size - table_end, p(n)%size, line, is_done)
    if (.not. is_done) return
    written = number_at(line, 1)
    number = number_at(line, 9)
    is_done = number >= 0 .and. iand(number, 1073741823_int64) <= pack_room
    if (.not. is_done) return
    call set_records(n, number)        ! for a pack that was found without its page
    number = number_at(line, 17)
    is_done = number >= 0 .and. number <= p(n)%size/pack_entry
    if (.not. is_done) return
    count = int(number)
    at = p(n)%size - table_end - pack_entry*count
    is_done = at >= 0
  end subroutine open_pack_table

  subroutine read_pack_entry(n, at, hash, place, is_done)
    integer, intent(in) :: n, at
    character(len=1), intent(inout) :: hash(:)
    type(value_place), intent(out) :: place
    logical, intent(out) :: is_done
    character(len=1) :: line(pack_entry)
    integer(int64) :: kind
    place%kind = 0
    place%pack = n
    place%frame = 0
    place%position = 0
    place%size = 0
    call read_pack(n, at, p(n)%size, line, is_done)
    if (.not. is_done) return
    call copy_part(line, 1, hash, 1, 32)
    kind = number_at(line, 33)
    call set_place(place, number_at(line, 41))
    is_done = (kind == kind_bytes .or. kind == kind_pieces) .and. place%size <= largest_piece .and. place%frame <= p(n)%size
    if (is_done) place%kind = int(kind)
  end subroutine read_pack_entry

  subroutine read_tables_ahead(n)      ! of these packs, at most tables_limit, first their ends, which tell where the tables begin
    integer, intent(in) :: n(:)
    integer(int64) :: written
    integer :: i, count, first
    logical :: is_done
    do i = 1, size(n)
      table_at(2*i - 1) = p(n(i))%address            ! the header
      table_length(2*i - 1) = 1
      call place_of_part(p(n(i))%address, p(n(i))%size, max(0, p(n(i))%size - table_end), table_at(2*i), table_length(2*i))
    end do
    call read_ahead(table_at(1:2*size(n)), table_length(1:2*size(n)))
    do i = 1, size(n)
      call open_pack_table(n(i), count, first, written, is_done)
      if (.not. is_done) first = 0
      call keep_part(p(n(i))%address, p(n(i))%size, first)
      call place_of_part(p(n(i))%address, p(n(i))%size, first, table_at(i), table_length(i))
    end do
    call read_ahead(table_at(1:size(n)), table_length(1:size(n)))
  end subroutine read_tables_ahead

  subroutine add_pack_values(n, is_done)             ! by the table at the end of the pack, which holds all values that wait
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    type(value_place) :: place
    integer :: i, count, at
    integer(int64) :: written
    call open_pack_table(n, count, at, written, is_done)
    do i = 1, count
      if (is_done) call read_pack_entry(n, at + (i - 1)*pack_entry, hash, place, is_done)
      if (is_done) call enter_place(hash, place)
      is_done = is_done .and. trouble == 0
      if (.not. is_done) return
    end do
  end subroutine add_pack_values
end module values
