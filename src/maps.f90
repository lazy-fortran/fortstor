! Sorted maps from keys to entries. A map is a tree whose nodes are values, and the borders of the nodes follow from the keys alone,
! so equal maps are the same value. See FORMAT.md.
module maps
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, get_hash, copy_part
  use values, only: put_value, find_value, value_size, read_value, mark_value, trouble
  implicit none
  private
  public :: start_map, add_to_map, end_map, open_map, next_in_map, removed, inline, hashed, key_limit, rest_limit, &
            entry_size, put_map_entry

  integer, parameter :: removed = 0, inline = 1, hashed = 2, below = 3
  integer, parameter :: key_limit = 255, rest_limit = 128
  integer, parameter :: level_limit = 5, node_limit = 1024, node_room = 524288       ! a full node has less than 410 KB

  character(len=1), allocatable :: node(:)           ! one for each level. The map that is made
  integer :: length(level_limit), entries(level_limit), nodes(level_limit)
  integer(int64) :: leaves(level_limit)              ! entries below the present node
  character(len=1) :: last_key(key_limit*level_limit)
  integer :: last_length(level_limit)
  character(len=1) :: node_hash(32*level_limit)      ! of the last node that ended on each level

  character(len=1), allocatable :: open_node(:)      ! the map that is read
  integer :: open_length(level_limit), open_at(level_limit), open_left(level_limit), depth

contains

  ! ------ Making

  subroutine start_map()
    integer :: i
    if (.not. allocated(node)) allocate (node(level_limit*node_room), open_node(level_limit*node_room))
    do i = 1, level_limit
      call clear_level(i)
      nodes(i) = 0
    end do
  end subroutine start_map

  subroutine clear_level(l)
    integer, intent(in) :: l
    length(l) = 16
    entries(l) = 0
    leaves(l) = 0
  end subroutine clear_level

  function zeros(key) result(r)        ! at the start of its hash
    character(len=1), intent(in) :: key(:)
    character(len=1) :: hash(32)
    integer :: r, bit
    call get_hash(key, hash)
    r = 0
    do while (r < 64)
      bit = iand(ishft(ichar(hash(r/8 + 1)), mod(r, 8) - 7), 1)
      if (bit == 1) return
      r = r + 1
    end do
  end function zeros

  function entry_size(key, rest) result(r)
    character(len=1), intent(in) :: key(:), rest(:)
    integer :: r
    r = 16 + size(key) + size(rest)
  end function entry_size

  subroutine put_map_entry(b, at, key, kind, rest)   ! behind b(at)
    character(len=1), intent(inout) :: b(:)
    character(len=1), intent(in) :: key(:), rest(:)
    integer, intent(in) :: at, kind
    call put_number(b, at + 1, ior(int(size(key), int64), ishft(int(kind, int64), 32)))
    call put_number(b, at + 9, int(size(rest), int64))
    call copy_part(key, 1, b, at + 17, size(key))
    call copy_part(rest, 1, b, at + 17 + size(key), size(rest))
  end subroutine put_map_entry

  subroutine add_to_map(key, kind, rest)             ! the keys come in their order
    character(len=1), intent(in) :: key(:), rest(:)
    integer, intent(in) :: kind
    call add_to_level(1, key, kind, rest, 1_int64)
  end subroutine add_to_map

  recursive subroutine add_to_level(l, key, kind, rest, count)
    integer, intent(in) :: l, kind
    character(len=1), intent(in) :: key(:), rest(:)
    integer(int64), intent(in) :: count
    call put_map_entry(node, (l - 1)*node_room + length(l), key, kind, rest)
    length(l) = length(l) + entry_size(key, rest)
    entries(l) = entries(l) + 1
    leaves(l) = leaves(l) + count
    last_length(l) = size(key)
    call copy_part(key, 1, last_key, (l - 1)*key_limit + 1, size(key))
    if (zeros(key) >= 7*l .or. entries(l) == node_limit) call end_node(l)
  end subroutine add_to_level

  recursive subroutine end_node(l)
    integer, intent(in) :: l
    character(len=1) :: rest(40), hash(32)
    integer :: at, n
    integer(int64) :: count
    at = (l - 1)*node_room
    call put_number(node, at + 1, int(l - 1, int64))
    call put_number(node, at + 9, int(entries(l), int64))
    call get_hash(node(at + 1:at + length(l)), hash)
    call put_value(node(at + 1:at + length(l)), n)
    call copy_part(hash, 1, rest, 1, 32)
    call copy_part(hash, 1, node_hash, 32*l - 31, 32)
    call put_number(rest, 33, leaves(l))
    count = leaves(l)
    nodes(l) = nodes(l) + 1
    call clear_level(l)
    if (l == level_limit) return
    at = (l - 1)*key_limit
    if (last_length(l) > 0) call add_to_level(l + 1, last_key(at + 1:at + last_length(l)), below, rest, count)
  end subroutine end_node

  subroutine end_map(hash, is_done)    ! the first level with a single node is the root
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    integer :: l
    do l = 1, level_limit
      if (nodes(l) == 0 .and. entries(l) == 0) last_length(l) = 0                    ! the empty map
      if (nodes(l) == 0 .or. entries(l) > 0) call end_node(l)
      if (nodes(l) == 1) exit
    end do
    is_done = l <= level_limit .and. trouble == 0
    if (.not. is_done) return
    call copy_part(node_hash, 32*l - 31, hash, 1, 32)
  end subroutine end_map

  ! ------ Reading, one map at a time

  subroutine open_map(hash, is_done)
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    if (.not. allocated(node)) call start_map()
    depth = 0
    call go_down(hash, is_done)
  end subroutine open_map

  subroutine go_down(hash, is_done)
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    integer :: n, base
    integer(int64) :: count
    is_done = depth < level_limit
    n = find_value(hash)
    if (n == 0) is_done = .false.
    if (.not. is_done) return
    call mark_value(n)                 ! for cleaning.f90
    count = value_size(n)
    is_done = count >= 16 .and. count <= node_room
    if (.not. is_done) return
    base = depth*node_room
    depth = depth + 1
    open_length(depth) = int(count)
    call read_value(n, 0_int64, open_node(base + 1:base + open_length(depth)), is_done)
    open_at(depth) = 16
    if (is_done) open_left(depth) = int(number_at(open_node, base + 9))
  end subroutine go_down

  ! The next entry. kind is -1 at the end
  subroutine next_in_map(key, key_length, kind, rest, rest_length, is_done)
    character(len=1), intent(inout) :: key(:), rest(:)           ! key_limit and rest_limit bytes
    integer, intent(out) :: key_length, kind, rest_length
    logical, intent(out) :: is_done
    integer :: base, at
    integer(int64) :: head
    kind = -1
    key_length = 0
    rest_length = 0
    is_done = .true.
    do
      do while (depth > 0)
        if (open_left(depth) > 0) exit
        depth = depth - 1
      end do
      if (depth == 0) return
      base = (depth - 1)*node_room
      at = base + open_at(depth)
      is_done = open_at(depth) + 16 <= open_length(depth)
      if (.not. is_done) return
      head = number_at(open_node, at + 1)
      key_length = int(iand(head, 65535_int64))
      kind = int(ishft(head, -32))
      rest_length = int(iand(number_at(open_node, at + 9), 65535_int64))
      is_done = key_length <= key_limit .and. rest_length <= rest_limit .and. kind >= 0 .and. kind <= below &
        .and. open_at(depth) + 16 + key_length + rest_length <= open_length(depth)
      if (.not. is_done) return
      call copy_part(open_node, at + 17, key, 1, key_length)
      call copy_part(open_node, at + 17 + key_length, rest, 1, rest_length)
      open_at(depth) = open_at(depth) + 16 + key_length + rest_length
      open_left(depth) = open_left(depth) - 1
      if (kind /= below) return
      is_done = rest_length == 40
      if (is_done) call go_down(rest(1:32), is_done)
      if (.not. is_done) return
    end do
  end subroutine next_in_map
end module maps
