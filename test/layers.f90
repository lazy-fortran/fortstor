! A layered map gets random changes and has to say the same as a list of all keys, also after cleaning, opening and power cuts
program test_layers
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: open_disk, random, cut_power, writes_left
  use byte_numbers, only: put_number, number_at, are_equal
  use maps, only: removed, inline
  use key_pages, only: without_key
  use values, only: put_value, put_node, value_place, find_value
  use packs, only: p
  use names, only: set_name, find_name, name_at, names_layers, names_value
  use store, only: make_store, open_store, commit
  use cleaning, only: begin_cleaning, end_round
  use nodes, only: rest_limit, node_memory, node_reads, nodes_kept
  use layers, only: layered_map, new_layers, open_layers, change_layers, save_layers, find_in_layers, start_scan, next_in_scan, &
                    layer_limit, work
  use processor_ffi, only: can_seal
  use checks, only: check, note
  implicit none
  integer, parameter :: keys = 3000
  type(layered_map) :: x
  integer(int64) :: present(keys), saved(keys)       ! what each key leads to, 0: it is not there
  integer(int64) :: time, next
  character(len=1) :: none(1), text(5), hash(32), key(800), rest(rest_limit)
  integer :: turn, i, most, cleaned, scale
  character(len=1), allocatable :: junk(:)
  logical :: is_right, is_done, is_calm

  none(1) = ' '
  do i = 1, 5
    text(i) = 'x'
  end do
  allocate (junk(1048576))
  do i = 1, size(junk)
    junk(i) = 'j'
  end do
  node_memory = 200000                 ! about ten nodes, so that they come and go all the time
  call open_disk(1073741824)
  call make_store(without_key, none, 0, none, 1_int64, is_done)
  call check(is_done, 'store')
  call new_layers(x)
  do i = 1, keys
    present(i) = 0
    saved(i) = 0
  end do
  time = 1
  next = 0
  cleaned = 0
  scale = 1                            ! without instructions of the processor for hashes the test takes long
  if (can_seal() == 1) scale = 3
  is_calm = .false.
  work = 3                             ! joining takes longer than the next changes, so several merges run at the same time
  most = run(50*scale)
  call note('  little work on layers')
  work = 32
  most = run(67*scale)
  is_calm = .true.                     ! every power cut throws merges away that are not finished, so only now the number is limited
  most = run(20)
  most = run(33*scale)
  call check(most <= 20, 'few layers')
  is_calm = .false.
  call note('  enough work on layers')
  node_memory = 67108864
  call search_twice()
  call check(cleaned >= 3, 'cleaning')
  work = 0                             ! until there is no room for another layer
  most = run(100)
  call check(most == layer_limit - 1, 'most layers')
  call note('  no work on layers')
  work = 32
  do i = 1, keys
    call change(i, .false.)
  end do
  call save(.true.)
  call compare_all(1)
  do i = 1, 40                         ! one change each, until all layers are joined and nothing is left
    call change(1, mod(i, 2) == 1)
    call save(.true.)
  end do
  call compare_all(1)
  call check(x%count == 0, 'nothing is left')
  call note('  an empty map')
  call note('layers are right')

contains

  function run(turns) result(most)     ! most layers after a change
    integer, intent(in) :: turns
    integer :: most, count, i, k
    most = 0
    do turn = 1, turns
      count = 1 + random(30)
      if (random(20) == 0) count = 1000
      do i = 1, count
        call change(1 + random(keys), random(3) > 0)
      end do
      call compare_some(20)
      if (random(6) == 0 .and. .not. is_calm) then
        call interrupt()
      else
        call save(.true.)
      end if
      most = max(most, x%count)
      call check(nodes_kept <= node_memory, 'room of the nodes')
      do i = 1, layer_limit - 1        ! no two layers share a reader
        do k = i + 1, layer_limit
          call check(x%slot(i) /= x%slot(k), 'readers of the layers')
        end do
      end do
      call compare_some(20)
      if (random(12) == 0) call compare_all(1 + random(keys))
      if (random(25) == 0) call compare_all(1)
      if (mod(turn, 50) == 25 .and. work > 0) call clean_up()
      if (random(25) == 0 .and. .not. is_calm) call open_again()
    end do
  end function run

  subroutine search_twice()
    integer :: i, k, kind, length, rest_length
    integer(int64) :: before
    do k = 1, 2
      before = node_reads
      do i = 1, keys
        call make_key(i, length)
        call find_in_layers(x, key(1:length), kind, rest, rest_length, is_done)
        call check(is_done .and. (kind == inline .eqv. present(i) > 0), 'searching all keys')
      end do
      if (k == 1) call check(node_reads > before, 'the first search reads nodes')
      if (k == 2) call check(node_reads == before, 'the second search reads none')
    end do
  end subroutine search_twice

  subroutine change(i, is_there)
    integer, intent(in) :: i
    logical, intent(in) :: is_there
    character(len=1) :: b(100)
    integer :: k, length
    call make_key(i, length)
    next = next + 1
    present(i) = 0
    if (is_there) present(i) = next
    call put_number(b, 1, next)
    do k = 9, 100
      b(k) = 'r'
    end do
    if (is_there) call change_layers(x, key(1:length), inline, b(1:8 + mod(int(next), 92)), is_done)
    if (.not. is_there) call change_layers(x, key(1:length), removed, b(1:0), is_done)
    call check(is_done, 'a change')
  end subroutine change

  subroutine save(is_kept)
    logical, intent(in) :: is_kept
    integer :: i
    call save_layers(x, hash, is_done)
    call check(is_done, 'saving')
    call check(x%count < layer_limit .and. x%waiting == 0, 'room for more layers')
    if (.not. is_kept) return
    call set_name(text, names_layers, hash)
    time = time + 1
    call commit(time, is_done)
    call check(is_done, 'commit')
    do i = 1, keys
      saved(i) = present(i)
    end do
  end subroutine save

  subroutine interrupt()               ! before the name leads to the new layers
    integer :: i
    call save(.false.)
    call cut_power(50)
    call open_again()
    do i = 1, keys
      present(i) = saved(i)
    end do
  end subroutine interrupt

  subroutine open_again()
    character(len=1) :: found(100)
    integer :: n, length, kind
    integer(int64) :: at
    call open_store(without_key, none, 0, is_right, is_done)
    call check(is_right .and. is_done, 'open')
    n = find_name(text)
    if (n == 0) then
      call new_layers(x)
      return
    end if
    call name_at(n, found, length, kind, hash, at)
    call check(kind == names_layers, 'kind of the name')
    call open_layers(x, hash, is_done)
    call check(is_done, 'layers open')
  end subroutine open_again

  function has_written() result(r)     ! an unfinished merge has written nodes
    logical :: r
    integer :: m
    r = .false.
    do m = 1, size(x%inputs)
      if (x%inputs(m) > 0) r = r .or. x%joined(m)%nodes(1) > 0
    end do
  end function has_written

  function pack_of(hash, is_node) result(r)          ! of a value that has to stand in a pack for nodes or not
    character(len=1), intent(in) :: hash(:)
    logical, intent(in) :: is_node
    integer :: r
    type(value_place) :: place
    logical :: is_right
    call find_value(hash, place, is_done)
    call check(is_done .and. place%kind > 0 .and. place%pack > 0, 'a value in a pack')
    r = place%pack
    is_right = p(r)%holds_nodes .eqv. is_node
    call check(is_right, 'values and nodes in packs of their own')
  end function pack_of

  subroutine fill_region(is_node)      ! with what nobody needs
    logical, intent(in) :: is_node
    character(len=1) :: other(32)
    integer :: i, k
    do i = 1, 64
      do k = 1, size(junk), 4096
        junk(k) = achar(random(256))
      end do
      call put_number(junk, 1, next + i)
      if (is_node) call put_node(junk, other)
      if (.not. is_node) call put_value(junk, other)
    end do
  end subroutine fill_region

  subroutine clean_up()                ! while layers are being joined. The regions with their nodes and with a value are full
    integer :: i, before, node_before
    character(len=1) :: kept(32), kept_name(1)
    logical :: is_over
    do i = 1, 500                      ! cleaning removes what an unfinished merge has written
      if (work /= 3 .or. has_written()) exit
      call change(1 + random(keys), .true.)
      call save(.true.)
    end do
    call check(work /= 3 .or. has_written(), 'a merge in the middle')
    kept_name(1) = 'v'
    node_before = 0
    call put_number(junk, 1, next)
    call put_value(junk(1:100), kept)
    call set_name(kept_name, names_value, kept)
    call fill_region(.true.)
    call fill_region(.false.)
    before = pack_of(kept, .false.)
    if (x%count > 0) node_before = pack_of(x%hash(1:32), .true.)
    time = time + 1
    writes_left = -1
    call begin_cleaning(time, is_done)
    is_over = .not. is_done
    do while (.not. is_over)
      call end_round(is_over, is_done)
    end do
    call check(is_done, 'clean')
    call check(pack_of(kept, .false.) /= before, 'cleaning moves a value')
    if (x%count > 0) call check(pack_of(x%hash(1:32), .true.) /= node_before, 'cleaning moves a node')
    cleaned = cleaned + 1
    if (work /= 3) return
    work = 10000                       ! what was being joined comes to its end
    call change(1, .true.)
    call save(.true.)
    call compare_all(1)
    work = 3
  end subroutine clean_up

  subroutine compare_some(count)
    integer, intent(in) :: count
    integer :: turn, i, length, kind, rest_length
    do turn = 1, count
      i = 1 + random(keys)
      call make_key(i, length)
      call find_in_layers(x, key(1:length), kind, rest, rest_length, is_done)
      call check(is_done .and. (kind == inline) .eqv. present(i) > 0, 'a key is there or not')
      if (kind == inline) call compare_rest(i, rest, rest_length)
      call find_in_layers(x, key(1:length - 1), kind, rest, rest_length, is_done)
      call check(is_done .and. kind == -1, 'a key that nobody wrote')
    end do
  end subroutine compare_some

  subroutine compare_rest(i, rest, length)
    integer, intent(in) :: i, length
    character(len=1), intent(in) :: rest(:)
    call check(length == 8 + mod(int(present(i)), 92), 'length of an entry')
    call check(number_at(rest, 1) == present(i), 'the latest entry')
  end subroutine compare_rest

  subroutine compare_all(first)        ! in the order of the keys from this one on. Changes that wait are not among them
    integer, intent(in) :: first
    integer :: i, length, f
    call check(x%waiting == 0, 'nothing waits')
    call make_key(first, length)
    call start_scan(x, key(1:length), is_done)
    call check(is_done, 'scan')
    do i = first, keys
      if (present(i) == 0) cycle
      call make_key(i, length)
      f = x%found
      call check(f > 0, 'a scan ends too early')
      call check(x%scanner(f)%key_length == length, 'length of a key')
      call check(are_equal(x%scanner(f)%key(1:length), key(1:length)), 'order of the keys')
      call compare_rest(i, x%scanner(f)%rest, x%scanner(f)%rest_length)
      call next_in_scan(x, is_done)
      call check(is_done, 'next')
    end do
    call check(x%found == 0, 'the scan ends with the last key')
  end subroutine compare_all

  subroutine make_key(i, length)       ! some are long, so that nodes also end because they are full
    integer, intent(in) :: i
    integer, intent(out) :: length
    integer :: j, n
    n = i
    do j = 6, 1, -1
      key(j) = achar(48 + mod(n, 10))
      n = n/10
    end do
    length = 8 + mod(i, 5)*mod(i, 11)*15
    do j = 7, length
      key(j) = 'k'
    end do
  end subroutine make_key
end program test_layers
