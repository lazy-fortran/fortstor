! Sorted maps from keys to entries. A map is a tree whose nodes are values, and the borders of the nodes follow from the entries
! alone, so equal maps are the same value. See FORMAT.md. Any number of maps can be made and read at the same time.
module maps
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, get_hash, copy_part, order_of
  use writing, only: trouble
  use values, only: put_node
  use nodes, only: kept, take_node, leave_node, below, key_limit, rest_limit
  use marks, only: mark_node
  implicit none
  private
  public :: map_writer, start_map, add_to_map, end_map, map_reader, open_map, open_map_at, next_in_map, removed, inline, hashed, &
            entry_size, put_map_entry

  integer, parameter :: removed = 0, inline = 1, hashed = 2
  integer, parameter :: level_limit = 5
  integer, parameter :: full_node = 65536, node_room = full_node + 16 + key_limit + rest_limit

  type :: map_writer                   ! a map that is made
    character(len=1), allocatable :: node(:)         ! one for each level
    integer :: length(level_limit), entries(level_limit), nodes(level_limit)
    integer(int64) :: leaves(level_limit)            ! entries below the present node
    character(len=1) :: last_key(key_limit*level_limit)
    integer :: last_length(level_limit)
    character(len=1) :: node_hash(32*level_limit)    ! of the last node that ended on each level
    integer(int64) :: count            ! entries of the whole map
  end type map_writer

  type :: map_reader                   ! a map that is read, with the entry that next_in_map found
    character(len=1) :: key(key_limit), rest(rest_limit)
    integer :: key_length, rest_length
    integer :: kind                    ! -1: there is none
    character(len=1) :: hash(32*level_limit)         ! of the present node on each level
    integer :: node(level_limit)       ! its place in kept
    integer(int64) :: stamp(level_limit)             ! if kept has another one there, the node had to go
    integer :: next(level_limit), left(level_limit)  ! entry of the node, how many there are from it on
    integer :: depth
  end type map_reader

contains

  ! ------ Making

  subroutine start_map(w)
    type(map_writer), intent(inout) :: w
    integer :: i
    if (.not. allocated(w%node)) allocate (w%node(level_limit*node_room))
    do i = 1, level_limit
      call clear_level(w, i)
      w%nodes(i) = 0
    end do
    w%count = 0
  end subroutine start_map

  subroutine clear_level(w, l)
    type(map_writer), intent(inout) :: w
    integer, intent(in) :: l
    w%length(l) = 16
    w%entries(l) = 0
    w%leaves(l) = 0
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

  subroutine add_to_map(w, key, kind, rest)          ! the keys come in their order
    type(map_writer), intent(inout) :: w
    character(len=1), intent(in) :: key(:), rest(:)
    integer, intent(in) :: kind
    w%count = w%count + 1
    call add_to_level(w, 1, key, kind, rest, 1_int64)
  end subroutine add_to_map

  recursive subroutine add_to_level(w, l, key, kind, rest, count)
    type(map_writer), intent(inout) :: w
    integer, intent(in) :: l, kind
    character(len=1), intent(in) :: key(:), rest(:)
    integer(int64), intent(in) :: count
    call put_map_entry(w%node, (l - 1)*node_room + w%length(l), key, kind, rest)
    w%length(l) = w%length(l) + entry_size(key, rest)
    w%entries(l) = w%entries(l) + 1
    w%leaves(l) = w%leaves(l) + count
    w%last_length(l) = size(key)
    call copy_part(key, 1, w%last_key, (l - 1)*key_limit + 1, size(key))
    if (w%length(l) >= full_node) then
      call end_node(w, l)
    else if (zeros(key) >= 7*l) then
      call end_node(w, l)
    end if
  end subroutine add_to_level

  recursive subroutine end_node(w, l)
    type(map_writer), intent(inout) :: w
    integer, intent(in) :: l
    character(len=1) :: rest(40), hash(32), key(key_limit)
    integer :: at
    integer(int64) :: count
    at = (l - 1)*node_room
    call put_number(w%node, at + 1, int(l - 1, int64))
    call put_number(w%node, at + 9, int(w%entries(l), int64))
    call put_node(w%node(at + 1:at + w%length(l)), hash)
    call copy_part(hash, 1, rest, 1, 32)
    call copy_part(hash, 1, w%node_hash, 32*l - 31, 32)
    call put_number(rest, 33, w%leaves(l))
    count = w%leaves(l)
    w%nodes(l) = w%nodes(l) + 1
    call clear_level(w, l)
    if (l == level_limit .or. w%last_length(l) == 0) return
    call copy_part(w%last_key, (l - 1)*key_limit + 1, key, 1, w%last_length(l))
    call add_to_level(w, l + 1, key(1:w%last_length(l)), below, rest, count)
  end subroutine end_node

  subroutine end_map(w, hash, is_done) ! the first level with a single node is the root
    type(map_writer), intent(inout) :: w
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    integer :: l
    do l = 1, level_limit
      if (w%nodes(l) == 0 .and. w%entries(l) == 0) w%last_length(l) = 0              ! the empty map
      if (w%nodes(l) == 0 .or. w%entries(l) > 0) call end_node(w, l)
      if (w%nodes(l) == 1) exit
    end do
    is_done = l <= level_limit .and. trouble == 0
    if (.not. is_done) return
    call copy_part(w%node_hash, 32*l - 31, hash, 1, 32)
  end subroutine end_map

  ! ------ Reading

  subroutine open_map(r, hash, is_done)
    type(map_reader), intent(inout) :: r
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    r%depth = 0
    r%kind = -1
    call go_down(r, hash, .false., is_done)
  end subroutine open_map

  subroutine open_map_at(r, hash, key, is_done)      ! next_in_map then gives the first entry whose key is not before this one
    type(map_reader), intent(inout) :: r
    character(len=1), intent(in) :: hash(:), key(:)
    logical, intent(out) :: is_done
    integer :: kind
    r%depth = 0
    r%kind = -1
    call go_down(r, hash, .true., is_done)
    do while (is_done)
      call go_to(r, key, kind, is_done)
      if (kind /= below .or. .not. is_done) return
      call take_entry(r, is_done)
      if (is_done) call go_below(r, .true., is_done)
    end do
  end subroutine open_map_at

  subroutine go_down(r, hash, is_search, is_done)
    type(map_reader), intent(inout) :: r
    character(len=1), intent(in) :: hash(:)
    logical, intent(in) :: is_search
    logical, intent(out) :: is_done
    integer :: d
    d = r%depth + 1
    is_done = d <= level_limit
    if (.not. is_done) return
    call mark_node(hash)               ! for cleaning.f90
    call take_node(hash, is_search, r%node(d), is_done)
    if (.not. is_done) return
    call copy_part(hash, 1, r%hash, 32*d - 31, 32)
    r%stamp(d) = kept(r%node(d))%stamp
    r%depth = d
    r%next(d) = 1
    r%left(d) = size(kept(r%node(d))%place)
  end subroutine go_down

  subroutine go_up(r)
    type(map_reader), intent(inout) :: r
    call leave_node(r%node(r%depth), r%stamp(r%depth))
    r%depth = r%depth - 1
  end subroutine go_up

  subroutine go_below(r, is_search, is_done)         ! into the node that the present entry names
    type(map_reader), intent(inout) :: r
    logical, intent(in) :: is_search
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    is_done = r%rest_length == 40
    if (.not. is_done) return
    call copy_part(r%rest, 1, hash, 1, 32)
    call go_down(r, hash, is_search, is_done)
  end subroutine go_below

  subroutine hold_node(r, n, is_done)  ! n: place of the present node in kept. It is taken again if it had to go
    type(map_reader), intent(inout) :: r
    integer, intent(out) :: n
    logical, intent(out) :: is_done
    integer :: d
    d = r%depth
    n = r%node(d)
    is_done = kept(n)%stamp == r%stamp(d)
    if (is_done) return
    call take_node(r%hash(32*d - 31:32*d), .false., n, is_done)
    if (.not. is_done) return
    r%node(d) = n
    r%stamp(d) = kept(n)%stamp
  end subroutine hold_node

  subroutine take_entry(r, is_done)    ! the next one of the present node
    type(map_reader), intent(inout) :: r
    logical, intent(out) :: is_done
    integer :: n, at, d
    integer(int64) :: head
    call hold_node(r, n, is_done)
    if (.not. is_done) return
    d = r%depth
    at = kept(n)%place(r%next(d))
    head = number_at(kept(n)%content, at + 1)
    r%key_length = int(iand(head, 65535_int64))
    r%kind = int(ishft(head, -32))
    r%rest_length = int(number_at(kept(n)%content, at + 9))
    call copy_part(kept(n)%content, at + 17, r%key, 1, r%key_length)
    call copy_part(kept(n)%content, at + 17 + r%key_length, r%rest, 1, r%rest_length)
    r%next(d) = r%next(d) + 1
    r%left(d) = r%left(d) - 1
  end subroutine take_entry

  subroutine go_to(r, key, kind, is_done)            ! the first entry of the present node whose key is not before this one
    type(map_reader), intent(inout) :: r
    character(len=1), intent(in) :: key(:)
    integer, intent(out) :: kind       ! -1: there is none
    logical, intent(out) :: is_done
    integer :: n, d, first, behind, middle, at, length
    kind = -1
    call hold_node(r, n, is_done)
    if (.not. is_done) return
    d = r%depth
    first = r%next(d)
    behind = first + r%left(d)
    do while (first < behind)
      middle = (first + behind)/2
      at = kept(n)%place(middle)
      length = ichar(kept(n)%content(at + 1)) + 256*ichar(kept(n)%content(at + 2))
      if (order_of(kept(n)%content(at + 17:at + 16 + length), key) < 0) then
        first = middle + 1
      else
        behind = middle
      end if
    end do
    r%left(d) = r%left(d) - (first - r%next(d))
    r%next(d) = first
    if (r%left(d) > 0) kind = ichar(kept(n)%content(kept(n)%place(first) + 5))
  end subroutine go_to

  subroutine next_in_map(r, is_done)   ! kind is -1 at the end
    type(map_reader), intent(inout) :: r
    logical, intent(out) :: is_done
    is_done = .true.
    do
      do while (r%depth > 0)
        if (r%left(r%depth) > 0) exit
        call go_up(r)
      end do
      r%kind = -1
      r%key_length = 0
      r%rest_length = 0
      if (r%depth == 0) return
      call take_entry(r, is_done)
      if (.not. is_done .or. r%kind /= below) return
      call go_below(r, .false., is_done)
      if (.not. is_done) return
    end do
  end subroutine next_in_map
end module maps
