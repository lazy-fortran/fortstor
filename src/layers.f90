! Large maps whose entries change at random keys: a list of ordinary maps, of which each one tells what changed after those behind
! it. So a change writes only what is new. As soon as the maps before one have as many entries together as it has, all of them are
! joined, step by step while the map changes. An entry is written again about once for each doubling of the map.
module layers
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part, order_of
  use values, only: put_node, value_size, read_value
  use marks, only: mark_rounds
  use maps, only: map_writer, start_map, add_to_map, end_map, map_reader, open_map, open_map_at, next_in_map, removed, &
                  entry_size, put_map_entry
  use nodes, only: key_limit, rest_limit
  implicit none
  private
  public :: layered_map, new_layers, open_layers, change_layers, save_layers, find_in_layers, start_scan, next_in_scan, &
            read_layer_list, layer_limit, list_line, work

  integer, parameter :: layer_limit = 40, merge_limit = 4, list_line = 40
  integer, parameter :: waiting_limit = 65536, waiting_room = 16777216
  integer, parameter :: longest_entry = 16 + key_limit + rest_limit
  integer(int64) :: work = 32          ! entries that are joined for each one that is new. Tests also take less

  type :: layered_map
    integer :: count                   ! of the layers. The first one is the newest
    character(len=1) :: hash(32*layer_limit)
    integer(int64) :: entries(layer_limit)
    integer :: slot(layer_limit)       ! of its reader below
    type(map_reader) :: finder(layer_limit)          ! keeps the nodes of its layer that were read last

    character(len=1), allocatable :: line(:)         ! changes that no layer has yet, as entries of a map
    integer, allocatable :: at(:)      ! their places in the order of the keys
    integer :: waiting, used
    type(map_writer) :: new

    integer :: inputs(merge_limit)     ! layers that are being joined, 0: this place is free
    integer :: behind(merge_limit)     ! layers that are older than those
    type(map_writer) :: joined(merge_limit)
    type(map_reader) :: input(merge_limit*layer_limit)
    integer :: round                   ! of cleaning, which removes what an unfinished merge has written

    type(map_reader) :: scanner(layer_limit)
    integer :: scanned                 ! layers when the scan began
    integer :: found                   ! scanner with the present entry, 0: the scan is at the end
  end type layered_map

contains

  subroutine new_layers(x)
    type(layered_map), intent(inout) :: x
    integer :: i
    if (.not. allocated(x%line)) allocate (x%line(waiting_room), x%at(waiting_limit))
    x%count = 0
    do i = 1, layer_limit
      x%slot(i) = i                    ! those behind the last layer are free
    end do
    x%waiting = 0
    x%used = 0
    x%scanned = 0
    x%found = 0
    call forget_merges(x)
  end subroutine new_layers

  subroutine forget_merges(x)
    type(layered_map), intent(inout) :: x
    integer :: m
    do m = 1, merge_limit
      x%inputs(m) = 0
    end do
    x%round = mark_rounds
  end subroutine forget_merges

  subroutine open_layers(x, hash, is_done)
    type(layered_map), intent(inout) :: x
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    character(len=1) :: list(layer_limit*list_line)
    integer :: i
    call new_layers(x)
    call read_layer_list(hash, list, x%count, is_done)
    do i = 1, x%count
      call copy_part(list, list_line*(i - 1) + 1, x%hash, 32*i - 31, 32)
      x%entries(i) = number_at(list, list_line*(i - 1) + 33)
    end do
  end subroutine open_layers

  subroutine read_layer_list(hash, list, count, is_done)
    character(len=1), intent(in) :: hash(:)
    character(len=1), intent(inout) :: list(:)
    integer, intent(out) :: count
    logical, intent(out) :: is_done
    integer(int64) :: length
    count = 0
    length = value_size(hash)
    is_done = length >= 0 .and. length <= size(list) .and. mod(length, int(list_line, int64)) == 0
    if (is_done) call read_value(hash, 0_int64, list(1:int(length)), is_done)
    if (is_done) count = int(length)/list_line
  end subroutine read_layer_list

  ! ------ Changes that wait

  subroutine find_waiting(x, key, i, is_there)       ! i: the first one whose key is not before this one
    type(layered_map), intent(in) :: x
    character(len=1), intent(in) :: key(:)
    integer, intent(out) :: i
    logical, intent(out) :: is_there
    integer :: behind, middle, order, first, length
    i = 1
    behind = x%waiting + 1
    is_there = .false.
    do while (i < behind)
      middle = (i + behind)/2
      first = x%at(middle) + 17
      length = int(iand(number_at(x%line, first - 16), 65535_int64))
      order = order_of(x%line(first:first + length - 1), key)
      if (order < 0) i = middle + 1
      if (order >= 0) behind = middle
      if (order == 0) is_there = .true.
    end do
  end subroutine find_waiting

  ! kind as in maps. removed: the key goes. is_done is false if so many changes wait that they have to be saved first
  subroutine change_layers(x, key, kind, rest, is_done)
    type(layered_map), intent(inout) :: x
    character(len=1), intent(in) :: key(:), rest(:)
    integer, intent(in) :: kind
    logical, intent(out) :: is_done
    integer :: i, k
    logical :: is_there
    is_done = x%waiting < waiting_limit .and. x%used + longest_entry <= waiting_room
    if (.not. is_done) return
    call find_waiting(x, key, i, is_there)
    if (.not. is_there) then
      do k = x%waiting, i, -1
        x%at(k + 1) = x%at(k)
      end do
      x%waiting = x%waiting + 1
    end if
    x%at(i) = x%used
    call put_map_entry(x%line, x%used, key, kind, rest)
    x%used = x%used + entry_size(key, rest)
  end subroutine change_layers

  subroutine take_waiting(x, i, key_first, rest_first, behind, kind)       ! places in line
    type(layered_map), intent(in) :: x
    integer, intent(in) :: i
    integer, intent(out) :: key_first, rest_first, behind, kind
    integer(int64) :: head
    head = number_at(x%line, x%at(i) + 1)
    kind = int(ishft(head, -32))
    key_first = x%at(i) + 17
    rest_first = key_first + int(iand(head, 65535_int64))
    behind = rest_first + int(number_at(x%line, x%at(i) + 9))
  end subroutine take_waiting

  ! ------ Finding

  subroutine find_in_layers(x, key, kind, rest, rest_length, is_done)      ! kind is -1 if there is none. Changes that wait count
    type(layered_map), intent(inout) :: x
    character(len=1), intent(in) :: key(:)
    integer, intent(out) :: kind, rest_length
    character(len=1), intent(inout) :: rest(:)       ! rest_limit bytes
    logical, intent(out) :: is_done
    integer :: i, s, first, middle, behind
    logical :: is_there
    is_done = .true.
    kind = -1
    rest_length = 0
    call find_waiting(x, key, i, is_there)
    if (is_there) then
      call take_waiting(x, i, first, middle, behind, kind)
      rest_length = behind - middle
      call copy_part(x%line, middle, rest, 1, rest_length)
    end if
    do i = 1, x%count
      if (kind >= 0) exit
      s = x%slot(i)
      call open_map_at(x%finder(s), x%hash(32*i - 31:32*i), key, is_done)
      if (is_done) call next_in_map(x%finder(s), is_done)
      if (.not. is_done) return
      if (x%finder(s)%kind == -1) cycle
      if (order_of(x%finder(s)%key(1:x%finder(s)%key_length), key) /= 0) cycle
      kind = x%finder(s)%kind
      rest_length = x%finder(s)%rest_length
      call copy_part(x%finder(s)%rest, 1, rest, 1, rest_length)
    end do
    if (kind == removed) kind = -1
  end subroutine find_in_layers

  subroutine choose(r, best)           ! the first key of all. Of equal ones the newest counts. 0: all are at their end
    type(map_reader), intent(in) :: r(:)
    integer, intent(out) :: best
    integer :: i
    best = 0
    do i = 1, size(r)
      if (r(i)%kind == -1) cycle
      if (best > 0) then
        if (order_of(r(i)%key(1:r(i)%key_length), r(best)%key(1:r(best)%key_length)) >= 0) cycle
      end if
      best = i
    end do
  end subroutine choose

  subroutine pass(r, best, count, is_done)           ! all go behind the key of the best one. count: so many had it
    type(map_reader), intent(inout) :: r(:)
    integer, intent(in) :: best
    integer, intent(out) :: count
    logical, intent(out) :: is_done
    integer :: i
    count = 0
    is_done = .true.
    do i = size(r), best, -1           ! the best one is the first of those with its key
      if (r(i)%kind == -1) cycle
      if (order_of(r(i)%key(1:r(i)%key_length), r(best)%key(1:r(best)%key_length)) /= 0) cycle
      call next_in_map(r(i), is_done)
      if (.not. is_done) return
      count = count + 1
    end do
  end subroutine pass

  ! All entries from this key on in their order. x%found tells which scanner has the present one, 0: there is none. Changes that
  ! wait are not among them, and saving or cleaning ends the scan
  subroutine start_scan(x, key, is_done)
    type(layered_map), intent(inout) :: x
    character(len=1), intent(in) :: key(:)
    logical, intent(out) :: is_done
    integer :: i
    is_done = .true.
    x%scanned = x%count
    x%found = 0
    do i = 1, x%count
      call open_map_at(x%scanner(i), x%hash(32*i - 31:32*i), key, is_done)
      if (is_done) call next_in_map(x%scanner(i), is_done)
      if (.not. is_done) return
    end do
    call find_present(x, is_done)
  end subroutine start_scan

  subroutine next_in_scan(x, is_done)
    type(layered_map), intent(inout) :: x
    logical, intent(out) :: is_done
    integer :: count
    is_done = x%found > 0
    if (.not. is_done) return
    call pass(x%scanner(1:x%scanned), x%found, count, is_done)
    if (is_done) call find_present(x, is_done)
  end subroutine next_in_scan

  subroutine find_present(x, is_done)  ! that was not removed
    type(layered_map), intent(inout) :: x
    logical, intent(out) :: is_done
    integer :: count
    is_done = .true.
    do
      call choose(x%scanner(1:x%scanned), x%found)
      if (x%found == 0) return
      if (x%scanner(x%found)%kind /= removed) return
      call pass(x%scanner(1:x%scanned), x%found, count, is_done)
      if (.not. is_done) return
    end do
  end subroutine find_present

  ! ------ Saving

  ! The hash of the map with all changes. A name has to lead to it before the next cleaning
  subroutine save_layers(x, hash, is_done)
    type(layered_map), intent(inout) :: x
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    character(len=1) :: list(layer_limit*list_line)
    integer(int64) :: left
    integer :: i
    if (x%round /= mark_rounds) call forget_merges(x)
    left = work*x%waiting
    is_done = .true.
    if (x%waiting > 0) call add_layer(x, is_done)
    call start_merge(x, is_done)
    do while (is_done .and. (left > 0 .or. x%count == layer_limit))
      call go_on(x, left, is_done)
      if (is_done) call start_merge(x, is_done)
      if (newest_merge(x) == 0) exit
    end do
    if (.not. is_done) return
    do i = 1, x%count
      call copy_part(x%hash, 32*i - 31, list, list_line*(i - 1) + 1, 32)
      call put_number(list, list_line*(i - 1) + 33, x%entries(i))
    end do
    call put_node(list(1:list_line*x%count), hash)
  end subroutine save_layers

  subroutine add_layer(x, is_done)     ! with the changes that wait
    type(layered_map), intent(inout) :: x
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    integer :: i, first, middle, behind, kind
    is_done = x%count < layer_limit    ! each layer is larger than all before it together, so this needs 2**39 entries
    if (.not. is_done) return
    call start_map(x%new)
    do i = 1, x%waiting
      call take_waiting(x, i, first, middle, behind, kind)
      if (kind == removed .and. x%count == 0) cycle  ! nothing older has it
      call add_to_map(x%new, x%line(first:middle - 1), kind, x%line(middle:behind - 1))
    end do
    call end_map(x%new, hash, is_done)
    if (.not. is_done) return
    x%waiting = 0
    x%used = 0
    if (x%new%count > 0) call exchange(x, 1, 0, hash, x%new%count)
  end subroutine add_layer

  subroutine exchange(x, first, count, hash, entries)            ! so many layers for one new, or for none if it is empty
    type(layered_map), intent(inout) :: x
    integer, intent(in) :: first, count
    character(len=1), intent(in) :: hash(:)
    integer(int64), intent(in) :: entries
    integer :: slot(layer_limit)
    integer :: i, new, shift
    new = 1
    if (entries == 0) new = 0
    shift = new - count
    do i = 1, layer_limit
      slot(i) = x%slot(i)
    end do
    if (shift > 0) then
      do i = x%count, first, -1
        call move_layer(x, i, i + shift)
      end do
    else
      do i = first + count, x%count
        call move_layer(x, i, i + shift)
      end do
    end if
    if (shift > 0) x%slot(first) = slot(x%count + 1)
    do i = shift + 1, 0                ! the readers of those that go are free
      x%slot(x%count + i) = slot(first - i + new)
    end do
    x%count = x%count + shift
    if (new == 0) return
    call copy_part(hash, 1, x%hash, 32*first - 31, 32)
    x%entries(first) = entries
  end subroutine exchange

  subroutine move_layer(x, from, to)
    type(layered_map), intent(inout) :: x
    integer, intent(in) :: from, to
    character(len=1) :: hash(32)
    call copy_part(x%hash, 32*from - 31, hash, 1, 32)
    call copy_part(hash, 1, x%hash, 32*to - 31, 32)
    x%entries(to) = x%entries(from)
    x%slot(to) = x%slot(from)
  end subroutine move_layer

  ! ------ Joining

  function newest_merge(x) result(r)   ! 0: there is none
    type(layered_map), intent(in) :: x
    integer :: r, m
    r = 0
    do m = 1, merge_limit
      if (x%inputs(m) == 0) cycle
      if (r == 0) r = m
      if (x%behind(m) > x%behind(r)) r = m
    end do
  end function newest_merge

  subroutine start_merge(x, is_done)   ! of the layers that are newer than those of all other merges, if there is enough
    type(layered_map), intent(inout) :: x
    logical, intent(out) :: is_done
    integer(int64) :: sum
    integer :: m, i, last, first, count
    is_done = .true.
    last = x%count
    m = newest_merge(x)
    if (m > 0) last = x%count - x%behind(m) - x%inputs(m)
    sum = 0
    count = 0
    do i = 1, last
      if (i > 1 .and. x%entries(i) <= sum) count = i
      sum = sum + x%entries(i)
    end do
    if (count == 0) return
    do m = 1, merge_limit
      if (x%inputs(m) == 0) exit
    end do
    if (m > merge_limit) return
    x%inputs(m) = count
    x%behind(m) = x%count - count
    call start_map(x%joined(m))
    first = (m - 1)*layer_limit
    do i = 1, count
      call open_map(x%input(first + i), x%hash(32*i - 31:32*i), is_done)
      if (is_done) call next_in_map(x%input(first + i), is_done)
      if (.not. is_done) exit
    end do
    if (.not. is_done) x%inputs(m) = 0
  end subroutine start_merge

  subroutine go_on(x, left, is_done)   ! with the newest merge, which is the shortest. So the older ones end later
    type(layered_map), intent(inout) :: x
    integer(int64), intent(inout) :: left            ! entries that may still be read
    logical, intent(out) :: is_done
    integer :: m, first, last, best, count, b
    is_done = .true.
    m = newest_merge(x)
    if (m == 0) return
    first = (m - 1)*layer_limit + 1
    last = first + x%inputs(m) - 1
    do while (left > 0 .or. x%count == layer_limit)
      call choose(x%input(first:last), best)
      if (best == 0) then
        call end_merge(x, m, is_done)
        return
      end if
      b = first + best - 1
      if (x%input(b)%kind /= removed .or. x%behind(m) > 0) then
        call add_to_map(x%joined(m), x%input(b)%key(1:x%input(b)%key_length), x%input(b)%kind, &
                        x%input(b)%rest(1:x%input(b)%rest_length))
      end if
      call pass(x%input(first:last), best, count, is_done)
      left = left - count
      if (.not. is_done) x%inputs(m) = 0
      if (.not. is_done) return
    end do
  end subroutine go_on

  subroutine end_merge(x, m, is_done)
    type(layered_map), intent(inout) :: x
    integer, intent(in) :: m
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    integer :: inputs
    inputs = x%inputs(m)
    x%inputs(m) = 0
    call end_map(x%joined(m), hash, is_done)
    if (.not. is_done) return
    call exchange(x, x%count - x%behind(m) - inputs + 1, inputs, hash, x%joined(m)%count)
  end subroutine end_merge
end module layers
