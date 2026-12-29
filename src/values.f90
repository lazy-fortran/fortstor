! Values under the hash of their bytes. New ones gather in memory until a pack is full. A value above 1 MiB is a list of pieces
! that are cut where the content says so, thus a change moves only the borders near it. See FORMAT.md.
module values
  use, intrinsic :: iso_fortran_env, only: int64
  use hashes, only: hash_state, start_hash, add_to_hash
  use store_disk, only: read_disk, write_disk, random_bytes
  use byte_numbers, only: number_at, put_number, get_hash, finish_hash, copy_part, clear_part
  use envelopes, only: envelope, seal_envelope, stored_size, kind_pack, kind_index
  use regions, only: take_place
  use packs, only: p, pack_count, add_pack, read_part, domain_key, read_envelope
  implicit none
  private
  public :: keep_value, mark_value, move_value, drop_value
  public :: open_values, find_value, value_hash, value_size, read_value, put_value, put_record, start_value, add_to_value, end_value
  public :: hash_pack, content_length
  public :: write_pack, write_envelope, trouble, trouble_disk, trouble_full, trouble_damage, pack_room
  public :: content, first_pending, value_count, value_limit, forget_values, close_value_gaps
  public :: add_index, make_index, add_pack_values, v, kind_bytes, kind_pieces, value_record

  integer, parameter :: kind_bytes = 1, kind_pieces = 2
  integer, parameter :: largest_record = 1048576, least_piece = 262144, largest_piece = 4194304
  integer, parameter :: pack_room = 8388608          ! content of a pack without its table
  integer, parameter :: table_room = 4194304
  integer, parameter :: trouble_disk = 1, trouble_full = 2, trouble_damage = 3
  integer :: trouble = 0                             ! nothing can be written any more

  type :: value_record
    integer(int64) :: h(4)             ! the hash, the highest byte first
    integer :: pack                    ! 0: it is among the content in memory, -1: it is gone
    integer :: position, size          ! of the record in the content of the pack
    integer :: kind
    logical :: is_alive                ! something leads to it, see cleaning.f90
    integer :: next                    ! with the same slot
  end type value_record
  type(value_record), allocatable :: v(:)
  integer, allocatable :: slot(:)      ! first value with this end of the hash
  integer :: value_count = 0, value_limit = 0, slot_mask = 0
  integer :: first_pending = 1         ! no value before it waits for a pack
  integer :: waiting = 0               ! so many do

  character(len=1), allocatable :: content(:)        ! of the next pack. Index files use it too
  character(len=1), allocatable :: stored(:)         ! the same as an envelope
  integer :: content_length = 0

  character(len=1), allocatable :: piece(:)          ! of the value that is being added
  character(len=1), allocatable :: list(:)           ! of its pieces
  integer :: piece_length, list_length, checked
  integer(int64) :: high, low          ! halves of the sum h of the format, so that no sum overflows
  logical :: is_cut
  type(hash_state) :: whole
  integer(int64) :: gear_high(256), gear_low(256)

  integer, parameter :: list_slots = 8, list_limit = 16384
  integer :: listed(list_slots) = [0, 0, 0, 0, 0, 0, 0, 0]       ! values whose lists are known
  integer :: listed_count(list_slots), next_listed = 1
  integer, allocatable :: part_value(:)
  integer(int64), allocatable :: part_end(:)
  integer, allocatable :: order(:), other(:)         ! of values that are sorted

contains

  function word_at(b, at) result(r)    ! 8 bytes, the highest first
    character(len=1), intent(in) :: b(:)
    integer, intent(in) :: at
    integer(int64) :: r
    integer :: i
    r = 0
    do i = at, at + 7
      r = ior(ishft(r, 8), int(ichar(b(i)), int64))
    end do
  end function word_at

  subroutine open_values(limit)
    integer, intent(in) :: limit
    character(len=1) :: b(1), hash(32)
    integer :: i, slots
    slots = 1024
    do while (slots < limit)
      slots = 2*slots
    end do
    slot_mask = slots - 1
    value_limit = limit
    allocate (v(limit), slot(slots), order(limit), other(limit))
    allocate (content(pack_room + table_room), stored(pack_room + table_room + 65536), piece(largest_piece), list(40*list_limit))
    allocate (part_value(list_slots*list_limit), part_end(list_slots*list_limit))
    do i = 0, 255
      b(1) = achar(i)
      call get_hash(b, hash)
      gear_high(i + 1) = ishft(number_at(hash, 1), -32)
      gear_low(i + 1) = iand(number_at(hash, 1), 4294967295_int64)
    end do
    call forget_values()
  end subroutine open_values

  subroutine forget_values()
    integer :: i
    do i = 1, slot_mask + 1
      slot(i) = 0
    end do
    do i = 1, list_slots
      listed(i) = 0
    end do
    value_count = 0
    first_pending = 1
    waiting = 0
    content_length = 0
  end subroutine forget_values

  ! ------ Finding

  function find_words(h1, h2, h3, h4) result(n)
    integer(int64), intent(in) :: h1, h2, h3, h4
    integer :: n
    n = slot(int(iand(h4, int(slot_mask, int64))) + 1)
    do while (n /= 0)
      if (v(n)%h(1) == h1 .and. v(n)%h(2) == h2 .and. v(n)%h(3) == h3 .and. v(n)%h(4) == h4) return
      n = v(n)%next
    end do
  end function find_words

  function find_value(hash) result(n)  ! its number, 0 if there is none
    character(len=1), intent(in) :: hash(:)
    integer :: n
    n = find_words(word_at(hash, 1), word_at(hash, 9), word_at(hash, 17), word_at(hash, 25))
  end function find_value

  subroutine value_hash(n, hash)
    integer, intent(in) :: n
    character(len=1), intent(inout) :: hash(:)
    integer :: i, j
    do i = 0, 3
      do j = 0, 7
        hash(8*i + j + 1) = achar(int(iand(ishft(v(n)%h(i + 1), 8*j - 56), 255_int64)))
      end do
    end do
  end subroutine value_hash

  subroutine new_value(hash, in_pack, position, length, kind, n)
    character(len=1), intent(in) :: hash(:)
    integer, intent(in) :: in_pack, position, length, kind
    integer, intent(out) :: n
    integer :: i, s
    n = 0
    if (value_count == value_limit) trouble = trouble_full
    if (value_count == value_limit) return
    value_count = value_count + 1
    n = value_count
    do i = 1, 4
      v(n)%h(i) = word_at(hash, 8*i - 7)
    end do
    v(n)%pack = in_pack
    v(n)%position = position
    v(n)%size = length
    v(n)%kind = kind
    v(n)%is_alive = .true.
    s = int(iand(v(n)%h(4), int(slot_mask, int64))) + 1
    v(n)%next = slot(s)
    slot(s) = n
  end subroutine new_value

  ! ------ Reading

  subroutine read_record(n, at, bytes, is_done)
    integer, intent(in) :: n, at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = n > 0
    if (is_done) is_done = at >= 0 .and. at + size(bytes) <= v(n)%size
    if (.not. is_done .or. size(bytes) == 0) return
    if (v(n)%pack == 0) then
      call copy_part(content, v(n)%position + at + 1, bytes, 1, size(bytes))
    else
      call read_part(v(n)%pack, v(n)%position + at, v(n)%position + v(n)%size, bytes, is_done)
    end if
  end subroutine read_record

  subroutine get_list(n, s, is_done)   ! s: where its pieces are known
    integer, intent(in) :: n
    integer, intent(out) :: s
    logical, intent(out) :: is_done
    character(len=1) :: line(4000)
    integer :: i, count, at, now
    integer(int64) :: sum
    is_done = .true.
    do i = 1, list_slots
      s = i
      if (listed(s) == n) return
    end do
    s = next_listed
    next_listed = mod(next_listed, list_slots) + 1
    listed(s) = 0
    count = v(n)%size/40
    is_done = count <= list_limit .and. count > 0
    sum = 0
    do i = 0, count - 1
      if (.not. is_done) return
      at = 40*mod(i, 100)
      now = min(4000, v(n)%size - 40*i)
      if (at == 0) call read_record(n, 40*i, line(1:now), is_done)
      if (.not. is_done) return
      part_value((s - 1)*list_limit + i + 1) = find_value(line(at + 1:at + 32))
      sum = sum + number_at(line, at + 33)
      part_end((s - 1)*list_limit + i + 1) = sum
    end do
    listed_count(s) = count
    listed(s) = n
  end subroutine get_list

  function value_size(n) result(r)     ! -1 if it cannot be read
    integer, intent(in) :: n
    integer(int64) :: r
    integer :: s
    logical :: is_done
    r = v(n)%size
    if (v(n)%kind == kind_bytes) return
    call get_list(n, s, is_done)
    r = -1
    if (is_done) r = part_end((s - 1)*list_limit + listed_count(s))
  end function value_size

  ! Bytes of a value from the position on, which counts from 0
  subroutine read_value(n, position, bytes, is_done)
    integer, intent(in) :: n
    integer(int64), intent(in) :: position
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: s, low, high, middle, base, done, now
    integer(int64) :: first, at
    is_done = n > 0
    if (.not. is_done .or. size(bytes) == 0) return
    if (v(n)%kind == kind_bytes) then
      is_done = position <= v(n)%size
      if (is_done) call read_record(n, int(position), bytes, is_done)
      return
    end if
    call get_list(n, s, is_done)
    if (.not. is_done) return
    base = (s - 1)*list_limit
    is_done = position + size(bytes) <= part_end(base + listed_count(s))
    low = 1                                          ! the first piece that ends behind the position
    high = listed_count(s)
    do while (low < high)
      middle = (low + high)/2
      if (part_end(base + middle) > position) high = middle
      if (part_end(base + middle) <= position) low = middle + 1
    end do
    done = 0
    do while (is_done .and. done < size(bytes))
      first = 0
      if (low > 1) first = part_end(base + low - 1)
      at = position + done - first
      now = int(min(int(size(bytes) - done, int64), part_end(base + low) - first - at))
      call read_record(part_value(base + low), int(at), bytes(done + 1:done + now), is_done)
      done = done + now
      low = low + 1
    end do
  end subroutine read_value

  ! ------ Adding

  subroutine put_record(kind, bytes, hash, n)        ! 0: trouble
    integer, intent(in) :: kind
    character(len=1), intent(in) :: bytes(:), hash(:)
    integer, intent(out) :: n
    integer :: length
    n = find_value(hash)
    if (n /= 0 .or. trouble /= 0) return
    length = (size(bytes) + 7)/8*8
    if (content_length + length > pack_room .or. 64*waiting + 72 > table_room) call write_pack()
    if (trouble /= 0) return
    call new_value(hash, 0, content_length, size(bytes), kind, n)
    if (n == 0) return
    waiting = waiting + 1
    call copy_part(bytes, 1, content, content_length + 1, size(bytes))
    call clear_part(content, content_length + size(bytes) + 1, content_length + length)
    content_length = content_length + length
  end subroutine put_record

  subroutine put_value(bytes, n)       ! at most 1 MiB
    character(len=1), intent(in) :: bytes(:)
    integer, intent(out) :: n
    character(len=1) :: hash(32)
    call get_hash(bytes, hash)
    call put_record(kind_bytes, bytes, hash, n)
  end subroutine put_value

  ! A value of any size: start_value, its bytes in parts, end_value
  subroutine start_value(length)
    integer(int64), intent(in) :: length
    is_cut = length > largest_record
    piece_length = 0
    list_length = 0
    checked = 0
    high = 0
    low = 0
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
    integer(int64), parameter :: half = 4294967295_int64
    integer :: i, border, c
    do
      border = 0
      if (checked == 0) checked = least_piece - 64   ! the bytes before leave no trace in the sum when a border is possible
      do i = checked + 1, piece_length
        c = ichar(piece(i)) + 1
        low = 2*low + gear_low(c)
        high = iand(2*high + gear_high(c) + ishft(low, -32), half)
        low = iand(low, half)
        if (i < least_piece) cycle
        if (high < 4096 .or. i == largest_piece) border = i
        if (border > 0) exit
      end do
      if (piece_length > checked) checked = piece_length
      if (border == 0) return
      call end_piece(border)
    end do
  end subroutine cut_pieces

  subroutine end_piece(length)         ! the rest becomes the start of the next one
    integer, intent(in) :: length
    character(len=1) :: hash(32)
    integer :: n, i
    call get_hash(piece(1:length), hash)
    call put_record(kind_bytes, piece(1:length), hash, n)
    if (list_length + 40 > size(list)) trouble = trouble_full
    if (trouble /= 0) list_length = 0
    do i = 1, 32
      list(list_length + i) = hash(i)
    end do
    call put_number(list, list_length + 33, int(length, int64))
    list_length = list_length + 40
    call copy_part(piece, length + 1, stored, 1, piece_length - length)
    call copy_part(stored, 1, piece, 1, piece_length - length)
    piece_length = piece_length - length
    checked = 0
    high = 0
    low = 0
  end subroutine end_piece

  subroutine end_value(n)              ! 0: trouble
    integer, intent(out) :: n
    character(len=1) :: hash(32)
    call finish_hash(whole, hash)
    if (is_cut .and. piece_length > 0) call end_piece(piece_length)
    if (is_cut) call put_record(kind_pieces, list(1:list_length), hash, n)
    if (.not. is_cut) call put_record(kind_bytes, piece(1:piece_length), hash, n)
    if (trouble /= 0) n = 0
  end subroutine end_value

  ! ------ Cleaning

  subroutine mark_value(n)             ! something leads to it, without its pieces
    integer, intent(in) :: n
    v(n)%is_alive = .true.
  end subroutine mark_value

  subroutine keep_value(n, is_done)
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    integer :: i, s, part
    is_done = .true.
    if (v(n)%is_alive) return
    v(n)%is_alive = .true.
    if (v(n)%kind == kind_bytes) return
    call get_list(n, s, is_done)
    do i = 1, listed_count(s)
      if (.not. is_done) return
      part = part_value((s - 1)*list_limit + i)
      is_done = part > 0
      if (is_done) v(part)%is_alive = .true.
    end do
  end subroutine keep_value

  subroutine move_value(n, is_done)    ! into the next pack
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    integer :: length
    call read_record(n, 0, piece(1:v(n)%size), is_done)
    if (.not. is_done) return
    length = (v(n)%size + 7)/8*8
    if (content_length + length > pack_room .or. 64*waiting + 72 > table_room) call write_pack()
    is_done = trouble == 0
    if (.not. is_done) return
    v(n)%pack = 0
    v(n)%position = content_length
    call copy_part(piece, 1, content, content_length + 1, v(n)%size)
    call clear_part(content, content_length + v(n)%size + 1, content_length + length)
    content_length = content_length + length
    waiting = waiting + 1
    first_pending = 1
  end subroutine move_value

  subroutine drop_value(n)             ! its number is free again after close_value_gaps
    integer, intent(in) :: n
    integer :: s, i
    s = int(iand(v(n)%h(4), int(slot_mask, int64))) + 1
    i = slot(s)
    if (i == n) slot(s) = v(n)%next
    do while (i /= n)
      if (v(i)%next == n) then
        v(i)%next = v(n)%next
        exit
      end if
      i = v(i)%next
    end do
    v(n)%pack = -1
    do i = 1, list_slots
      if (listed(i) == n) listed(i) = 0
    end do
  end subroutine drop_value

  subroutine close_value_gaps(place)   ! none waits for a pack
    integer, intent(inout) :: place(:)
    integer :: i, n, s
    do i = 1, slot_mask + 1
      slot(i) = 0
    end do
    do i = 1, list_slots
      listed(i) = 0
    end do
    n = 0
    do i = 1, value_count
      place(i) = 0
      if (v(i)%pack <= 0) cycle
      n = n + 1
      place(i) = n
      if (n < i) v(n) = v(i)
      s = int(iand(v(n)%h(4), int(slot_mask, int64))) + 1
      v(n)%next = slot(s)
      slot(s) = n
    end do
    value_count = n
    first_pending = n + 1
  end subroutine close_value_gaps

  ! ------ Packs and index files

  function is_below(a, b) result(r)    ! by unsigned bytes
    integer, intent(in) :: a, b
    logical :: r
    integer :: i
    integer(int64), parameter :: top = ishft(1_int64, 63)
    r = .false.
    do i = 1, 4
      if (v(a)%h(i) == v(b)%h(i)) cycle
      r = ieor(v(a)%h(i), top) < ieor(v(b)%h(i), top)
      return
    end do
  end function is_below

  subroutine sort_values(count)        ! those in order(1:count), by their hash. Runs of growing length are joined
    integer, intent(in) :: count
    integer :: width, first, i, j, k, middle, last
    logical :: takes_i
    width = 1
    do while (width < count)
      do first = 1, count, 1
        if (mod(first - 1, 2*width) /= 0) cycle
        i = first
        middle = min(count, first + width - 1)
        last = min(count, first + 2*width - 1)
        j = middle + 1
        do k = first, last
          takes_i = j > last
          if (.not. takes_i .and. i <= middle) takes_i = .not. is_below(order(j), order(i))
          if (takes_i) then
            other(k) = order(i)
            i = i + 1
          else
            other(k) = order(j)
            j = j + 1
          end if
        end do
      end do
      do k = 1, count
        order(k) = other(k)
      end do
      width = 2*width
    end do
  end subroutine sort_values

  subroutine put_entry(at, n, in_pack) ! of a table
    integer, intent(in) :: at, n, in_pack
    character(len=1) :: hash(32)
    call value_hash(n, hash)
    call copy_part(hash, 1, content, at + 1, 32)
    call put_number(content, at + 33, int(in_pack, int64))
    call put_number(content, at + 41, int(v(n)%position, int64))
    call put_number(content, at + 49, int(v(n)%size, int64))
    call put_number(content, at + 57, int(v(n)%kind, int64))
  end subroutine put_entry

  subroutine write_pack()              ! with all values that are in no pack yet
    character(len=1) :: hash(32), check(32)
    integer(int64) :: address
    integer :: i, count, n, length
    count = 0
    do i = first_pending, value_count
      if (v(i)%pack /= 0) cycle
      count = count + 1
      order(count) = i
    end do
    if (count == 0 .or. trouble /= 0) return
    call sort_values(count)
    do i = 1, count
      call put_entry(content_length + 64*(i - 1), order(i), 0)
    end do
    length = content_length + 64*count + 8
    call put_number(content, length - 7, int(count, int64))
    address = -1
    call write_envelope(kind_pack, content(1:length), length, address, hash, check)
    if (trouble /= 0) return
    call add_pack(address, length, hash, n)
    if (n == 0) trouble = trouble_full
    if (n == 0) return
    do i = 1, count
      v(order(i))%pack = n
    end do
    first_pending = value_count + 1
    waiting = 0
    content_length = 0
  end subroutine write_pack

  subroutine write_envelope(kind, bytes, length, address, hash, check)    ! address -1: at a free place
    integer, intent(in) :: kind, length
    character(len=1), intent(in) :: bytes(:)
    integer(int64), intent(inout) :: address
    character(len=1), intent(inout) :: hash(:), check(:)
    character(len=1) :: salt(32)
    type(envelope) :: e
    logical :: is_done
    if (address == -1) call take_place(stored_size(length), address)
    if (address == -1) trouble = trouble_full
    if (trouble /= 0) return
    call random_bytes(salt)
    call seal_envelope(e, domain_key, kind, salt, bytes, length, stored)
    call copy_part(e%header, 65, check, 1, 32)
    call get_hash(stored(1:stored_size(length)), hash)
    call write_disk(address, stored(1:stored_size(length)), is_done)
    if (.not. is_done) trouble = trouble_disk
  end subroutine write_envelope

  subroutine hash_pack(address, length, hash, is_done)           ! for an index file, if nothing else tells it
    integer(int64), intent(in) :: address
    integer, intent(in) :: length
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    call read_disk(address, stored(1:stored_size(length)), is_done)
    if (is_done) call get_hash(stored(1:stored_size(length)), hash)
  end subroutine hash_pack

  subroutine add_pack_values(n, is_done)             ! by the table at the end of the pack
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    character(len=1) :: line(64)
    integer :: i, count, at, value
    is_done = p(n)%size >= 8
    if (is_done) call read_part(n, p(n)%size - 8, p(n)%size, line(1:8), is_done)
    if (.not. is_done) return
    is_done = number_at(line, 1) >= 0 .and. number_at(line, 1) <= p(n)%size/64
    if (.not. is_done) return
    count = int(number_at(line, 1))
    at = p(n)%size - 8 - 64*count
    is_done = at >= 0
    do i = 1, count
      if (is_done) call read_part(n, at, p(n)%size, line, is_done)
      if (is_done) call take_entry(line, n, value, is_done)
      if (.not. is_done) return
      at = at + 64
    end do
  end subroutine add_pack_values

  subroutine take_entry(line, n, value, is_valid)    ! of a table
    character(len=1), intent(in) :: line(:)
    integer, intent(in) :: n
    integer, intent(out) :: value
    logical, intent(out) :: is_valid
    integer(int64) :: position, length, kind
    position = number_at(line, 41)
    length = number_at(line, 49)
    kind = number_at(line, 57)
    is_valid = position >= 0 .and. length >= 0 .and. position <= p(n)%size .and. (kind == kind_bytes .or. kind == kind_pieces)
    if (is_valid) is_valid = position + length <= p(n)%size
    value = find_value(line(1:32))
    if (is_valid .and. value == 0) call new_value(line(1:32), n, int(position), int(length), int(kind), value)
    is_valid = is_valid .and. value > 0
    if (.not. is_valid) return
    if (v(value)%pack == 0) then       ! it stood in a change before. As when it was written, the pack empties the memory
      v(value)%pack = n
      v(value)%position = int(position)
      waiting = waiting - 1
      if (waiting == 0) content_length = 0
    end if
  end subroutine take_entry

  subroutine make_index(first, last, length)         ! of these values, which are in packs, in content(1:length)
    integer, intent(in) :: first, last               ! length is 0 if all of them were dropped
    integer, intent(out) :: length
    integer :: i, least, most, count
    least = pack_count
    most = 1
    count = 0
    do i = first, last
      if (v(i)%pack <= 0) cycle
      count = count + 1
      least = min(least, v(i)%pack)
      most = max(most, v(i)%pack)
      order(count) = i
    end do
    length = 0
    if (count == 0) return
    call sort_values(count)
    call put_number(content, 1, int(most - least + 1, int64))
    call put_number(content, 9, int(count, int64))
    length = 16
    do i = least, most
      call copy_part(p(i)%hash, 1, content, length + 1, 32)
      call put_number(content, length + 33, int(p(i)%size, int64))
      call put_number(content, length + 41, p(i)%address)
      length = length + 48
    end do
    call clear_part(content, length + 1, (length + 63)/64*64)
    length = (length + 63)/64*64
    do i = 1, count
      call put_entry(length, order(i), v(order(i))%pack - least + 1)
      length = length + 64
    end do
  end subroutine make_index

  subroutine add_index(address, last_end, is_done)   ! uses content, so nothing may wait there
    integer(int64), intent(in) :: address
    integer(int64), intent(out) :: last_end          ! of the envelope
    logical, intent(out) :: is_done
    type(envelope) :: e
    integer :: i, n, count, entries, at, value, first
    call read_envelope(address, kind_index, e, content, is_done)
    last_end = address
    if (is_done) last_end = address + stored_size(e%size)
    if (is_done) is_done = e%size >= 16
    if (.not. is_done) return
    is_done = number_at(content, 1) >= 1 .and. number_at(content, 1) <= e%size/48 .and. number_at(content, 9) >= 0 &
      .and. number_at(content, 9) <= e%size/64
    if (.not. is_done) return
    count = int(number_at(content, 1))
    entries = int(number_at(content, 9))
    at = (16 + 48*count + 63)/64*64
    is_done = at + 64*entries == e%size
    if (.not. is_done) return
    first = value_count + 1
    do i = 1, entries                                ! with the number in this file at first
      n = int(iand(number_at(content, at + 64*i - 31), 1048575_int64))
      is_done = n >= 1 .and. n <= count
      if (is_done) call add_pack(number_at(content, 48*n + 9), int(number_at(content, 48*n + 1)), &
                                 content(48*n - 31:48*n), n)
      if (is_done) is_done = n > 0
      if (is_done) call take_entry(content(at + 64*i - 63:at + 64*i), n, value, is_done)
      if (.not. is_done) return
    end do
    if (first > value_count) return
    first_pending = value_count + 1
  end subroutine add_index
end module values
