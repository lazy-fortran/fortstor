! The nodes of maps that were read last stay in memory, so that a search does not read, check and expand its way through the same
! nodes again. Equal hashes are equal nodes, so nothing here can become wrong. All readers of maps share the room and hold no nodes
! themselves: they look into those here, and take one again if it had to go meanwhile.
module nodes
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, copy_part, are_equal
  use values, only: value_size, read_value
  implicit none
  private
  public :: node_memory, node_reads, nodes_kept, kept, open_nodes, take_node, leave_node, below, &
            key_limit, rest_limit

  integer(int64) :: node_memory = 134217728_int64    ! bytes of nodes that stay. A program sets it before it opens a store
  integer, parameter :: below = 3                    ! kind of an entry that leads to a node. The others are in maps.f90
  integer, parameter :: key_limit = 1024, rest_limit = 128
  integer, parameter :: largest_node = 66704         ! a full one and one more entry
  integer(int64) :: node_reads = 0                   ! nodes that were not in memory, to be looked at by tests
  integer(int64) :: nodes_kept = 0                   ! bytes
  integer, parameter :: usual_node = 4096, most_uses = 3

  type :: kept_node
    character(len=1), allocatable :: content(:)
    integer, allocatable :: place(:)   ! of its entries, each stands behind it. So a search can halve the node again and again
    character(len=1) :: hash(32)
    integer :: length                  ! 0: this place is free
    integer :: uses                    ! since the hand came by
    integer :: next                    ! place with the same start of the hash, 0: there is none
    integer(int64) :: stamp            ! another one for each node that comes here. 0: none is here
    logical :: is_passing              ! only going through a whole map has read it
  end type kept_node
  type(kept_node), allocatable :: kept(:)
  integer, allocatable :: first(:)     ! place for the start of a hash
  integer(int64) :: last_stamp = 0
  integer :: hand

contains

  subroutine open_nodes()
    integer :: i, places
    places = 16
    do while (places < 16777216 .and. int(places, int64)*usual_node < node_memory)
      places = 2*places
    end do
    if (allocated(kept)) then
      if (size(kept) < places) deallocate (kept, first)
    end if
    if (.not. allocated(kept)) allocate (kept(places), first(places))
    do i = 1, size(kept)
      if (allocated(kept(i)%content)) deallocate (kept(i)%content, kept(i)%place)
      kept(i)%length = 0
      kept(i)%stamp = 0
      first(i) = 0
    end do
    nodes_kept = 0
    hand = 0
  end subroutine open_nodes

  function start_of(hash) result(r)
    character(len=1), intent(in) :: hash(:)
    integer :: r
    r = int(iand(number_at(hash, 1), int(size(first) - 1, int64))) + 1
  end function start_of

  ! n: its place in kept. is_search: the node is likely to be needed again. Others go when the walk through the map is behind them
  subroutine take_node(hash, is_search, n, is_done)
    character(len=1), intent(in) :: hash(:)
    logical, intent(in) :: is_search
    integer, intent(out) :: n
    logical, intent(out) :: is_done
    is_done = .true.
    n = first(start_of(hash))
    do while (n > 0)
      if (are_equal(kept(n)%hash, hash)) exit
      n = kept(n)%next
    end do
    if (n == 0) then
      call read_node(hash, n, is_done)
      if (.not. is_done) return
      kept(n)%is_passing = .not. is_search
    else if (is_search) then
      kept(n)%uses = min(most_uses, kept(n)%uses + 1)
      kept(n)%is_passing = .false.
    end if
  end subroutine take_node

  subroutine leave_node(n, stamp)
    integer, intent(in) :: n
    integer(int64), intent(in) :: stamp
    if (kept(n)%stamp /= stamp) return
    if (kept(n)%is_passing) call drop(n)
  end subroutine leave_node

  subroutine read_node(hash, n, is_done)
    character(len=1), intent(in) :: hash(:)
    integer, intent(out) :: n
    logical, intent(out) :: is_done
    integer(int64) :: length
    integer :: s
    n = 0
    length = value_size(hash)
    is_done = length >= 16 .and. length <= largest_node
    if (.not. is_done) return
    call make_room(int(length))
    n = hand
    allocate (kept(n)%content(length))
    call read_value(hash, 0_int64, kept(n)%content, is_done)
    kept(n)%length = int(length)
    if (is_done) call find_entries(n, is_done)
    if (.not. is_done) then
      kept(n)%length = 0
      deallocate (kept(n)%content)
      return
    end if
    call copy_part(hash, 1, kept(n)%hash, 1, 32)
    last_stamp = last_stamp + 1
    kept(n)%stamp = last_stamp
    kept(n)%uses = 0
    s = start_of(hash)
    kept(n)%next = first(s)
    first(s) = n
    nodes_kept = nodes_kept + length
    node_reads = node_reads + 1
  end subroutine read_node

  subroutine find_entries(n, is_done)  ! is_done is false if they do not fill the node
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    integer(int64) :: count, head, rest
    integer :: i, at, key
    count = number_at(kept(n)%content, 9)
    is_done = count >= 0 .and. count <= kept(n)%length/16
    if (.not. is_done) return
    allocate (kept(n)%place(int(count)))
    at = 16
    do i = 1, int(count)
      is_done = at + 16 <= kept(n)%length
      if (.not. is_done) exit
      head = number_at(kept(n)%content, at + 1)
      rest = number_at(kept(n)%content, at + 9)
      key = int(iand(head, 4294967295_int64))
      is_done = key >= 0 .and. key <= key_limit .and. rest >= 0 .and. rest <= rest_limit .and. ishft(head, -32) <= below
      if (.not. is_done) exit
      kept(n)%place(i) = at
      at = at + 16 + key + int(rest)
    end do
    is_done = is_done .and. at == kept(n)%length
    if (.not. is_done) deallocate (kept(n)%place)
  end subroutine find_entries

  subroutine make_room(length)         ! at the hand. The nodes go that were not used since it last came by
    integer, intent(in) :: length
    do
      hand = mod(hand, size(kept)) + 1
      if (kept(hand)%length > 0) then
        kept(hand)%uses = kept(hand)%uses - 1
        if (kept(hand)%uses >= 0) cycle
        call drop(hand)
      end if
      if (nodes_kept == 0 .or. nodes_kept + length <= node_memory) return
    end do
  end subroutine make_room

  subroutine drop(n)
    integer, intent(in) :: n
    integer :: s, i
    s = start_of(kept(n)%hash)
    i = first(s)
    if (i == n) first(s) = kept(n)%next
    do while (i /= n)
      if (kept(i)%next == n) then
        kept(i)%next = kept(n)%next
        exit
      end if
      i = kept(i)%next
    end do
    nodes_kept = nodes_kept - kept(n)%length
    kept(n)%length = 0
    kept(n)%stamp = 0
    deallocate (kept(n)%content, kept(n)%place)
  end subroutine drop
end module nodes
