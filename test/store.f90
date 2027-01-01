! Keeps the state that a store should have beside it and compares, also after power cuts at random places.
program test_store
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: open_disk, read_disk, write_disk, flush_disk, cut_power, writes_left, random, damage_log, hide_log, &
                        damaged_kind, wipe, random_bytes, reads, bytes_read
  use processor_ffi, only: can_seal
  use byte_numbers, only: put_number, copy_part, are_equal, get_hash
  use writing, only: trouble, write_envelope, change_number
  use packs, only: p, pack_count
  use values, only: put_value, start_value, add_to_value, end_value, read_value, value_size, value_place, find_value, has_value, &
                    kind_pieces, open_pack_table, values_index
  use maps, only: map_writer, start_map, add_to_map, end_map, map_reader, open_map, open_map_at, next_in_map, inline, hashed
  use key_pages, only: by_password, by_recovery, by_key, without_key, make_recovery_key, memory_blocks
  use envelopes, only: format_version, version_digit, kind_pack, kind_index
  use blocks, only: domain_key, read_part, forget_blocks
  use names, only: set_name, remove_name, find_name, name_at, names_value, names_map, names_folder
  use store, only: make_store, find_version, open_store, commit, sum_up
  use recovery, only: recover_store
  use cleaning, only: begin_cleaning, keep_value, end_round, give_up_cleaning, restart
  use regions, only: free_regions, room_left, region_size, hold_region, let_go, take_region, &
                     continue_behind, for_packs, for_index, &
                     region_of, is_being_written
  use checks, only: check, note
  implicit none
  integer, parameter :: names = 12
  type(map_writer) :: writer
  type(map_reader) :: reader
  logical, parameter :: is_open = .false.            ! the Makefile makes a second test from this one, with an open store
  integer :: usual                     ! way to open the store
  character(len=1) :: password(9), recovery(32), key(32), no_hash(1)
  character(len=9), parameter :: word = 'open says'
  integer :: seed(names), proposed(names)            ! 0: the name does not exist. The content follows from the seed
  integer(int64) :: time = 1000
  character(len=1), allocatable :: b(:), c(:), waste_bytes(:)
  integer(int64) :: wasted = 0
  integer :: freed = 0
  integer :: i, turn, turns
  logical :: is_right, is_done
  allocate (b(6000000), c(6000000), waste_bytes(1048576))
  do i = 1, 1048576
    waste_bytes(i) = achar(0)
  end do
  no_hash(1) = ' '
  call open_disk(805306368)                          ! 12 regions
  do i = 1, 9
    password(i) = word(i:i)
  end do
  memory_blocks = 64
  call make_recovery_key(recovery)
  usual = by_password
  if (is_open) usual = without_key
  call make_store(by_password, password, 0, recovery, time, is_done)
  call check(.not. is_done, 'an empty password makes no store')
  call make_store(usual, password, 9, recovery, time, is_done)
  call check(is_done, 'a new store')
  do i = 1, names
    seed(i) = 0
  end do
  call open_again(usual)
  if (.not. is_open) call open_with_keys()
  call pretend_older()
  call note('  password and recovery key')
  call compare_large()
  call count_reads()
  call note('  large values')
  call compare_map()
  call note('  maps')
  turns = 6                            ! without the instructions of the processor each one takes long
  if (can_seal() == 1) turns = 80
  do turn = 1, turns
    call change_some()
    if (mod(turn, 7) == 0) call sum_up(time, is_done)
    if (mod(turn, 7) == 0) call check(is_done, 'start record')
    if (mod(turn, 5) == 0) call open_again(usual)
    if (mod(turn, 2) == 0) call interrupt()
    if (mod(turn, 9) == 0) call clean_up(.true.)
  end do
  call note('  power cuts and cleaning')
  if (can_seal() == 1) call check(freed > 5, 'cleaning freed regions several times')
  if (can_seal() == 1) call clean_folders()
  if (can_seal() == 1) call break_off()
  call note('  folders after cleaning')
  call hold()
  call note('  a region for the host')
  if (can_seal() == 1) call add_many()
  call note('  more values than the log may tell')
  call write_twice()
  call lose_start()
  call note('  without the newer start record')
  if (can_seal() == 1) call fail_quietly()
  call note('  a disk that writes something wrong')
  call recover()
  call note('  without start records')
  call fill_log()
  call note('  many small changes without a start record')
  call reorder()
  call note('  a disk that writes the last first')
  call lose_change()
  call note('  a damaged log')
  call note('store is right')

contains

  subroutine pretend_older()           ! the version in both start records
    integer :: version
    call find_version(version)
    call check(version == format_version, 'version of a new store')
    call write_version('1')
    call find_version(version)
    call check(version == 1, 'version of an older store')
    call open_store(usual, password, 9, is_right, is_done)
    call check(.not. is_done, 'an older store is refused')
    call write_version(version_digit)
    call open_again(usual)
  end subroutine pretend_older

  subroutine write_version(digit)
    character(len=1), intent(in) :: digit
    character(len=1) :: page(4096)
    integer :: place
    do place = 0, 1
      call read_disk(place*region_size, page, is_done)
      page(7) = digit
      call write_disk(place*region_size, page, is_done)
    end do
    call flush_disk(is_done)
  end subroutine write_version

  subroutine open_with_keys()
    call copy_part(domain_key, 1, key, 1, 32)
    call open_again(by_recovery)
    call open_again(by_key)
    key(32) = achar(ieor(ichar(key(32)), 1))
    call open_store(by_key, key, 32, is_right, is_done)
    call check(.not. is_done, 'a wrong key opens nothing')
    password(1) = 'O'
    call open_store(by_password, password, 9, is_right, is_done)
    call check(.not. is_right, 'a wrong password is refused')
    password(1) = 'o'
    call open_again(by_password)
  end subroutine open_with_keys

  function length_of(s) result(r)      ! small ones, some of several KiB, few above 1 MiB
    integer, intent(in) :: s
    integer :: r
    r = mod(s*31, 200)
    if (mod(s, 3) == 1) r = mod(s*7919, 60000)
    if (mod(s, 11) == 5) r = 1048000 + mod(s*10473, 3000000)
  end function length_of

  subroutine make_content(s, at, length)             ! into b
    integer, intent(in) :: s, at, length
    integer(int64) :: x
    integer :: i
    x = s + 1
    do i = 1, at + length
      if (mod(i, 4) == 1) x = mod(x*48271, 2147483647_int64)     ! Park, Miller, Stockmeyer (1993)
      if (i > at) b(i - at) = achar(iand(int(ishft(x, -5*mod(i, 4))), 255))
    end do
  end subroutine make_content

  subroutine put(s, hash, is_done)
    integer, intent(in) :: s
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    integer :: length, done, now
    length = length_of(s)
    call make_content(s, 0, length)
    call start_value(int(length, int64))
    done = 0
    do while (done < length)
      now = min(length - done, 1 + random(200000))
      call add_to_value(b(done + 1:done + now))
      done = done + now
    end do
    call end_value(hash, is_done)
  end subroutine put

  subroutine give_text(n, text)
    integer, intent(in) :: n
    character(len=1), intent(inout) :: text(:)
    text(1) = 'n'
    text(2) = achar(64 + n)
  end subroutine give_text

  subroutine compare(what)             ! all names with seed
    character(len=*), intent(in) :: what
    integer :: i, n, length, kind
    character(len=1) :: text(2), found(100), hash(32)
    integer(int64) :: at
    logical :: is_done
    do i = 1, names
      call give_text(i, text)
      n = find_name(text)
      call check((n > 0) .eqv. (seed(i) > 0), what)
      if (n == 0) cycle
      call name_at(n, found, length, kind, hash, at)
      call check(has_value(hash), what)
      call check(kind == names_value, what)
      length = length_of(seed(i))
      call check(value_size(hash) == length, what)
      call read_value(hash, 0_int64, c(1:length), is_done)
      call check(is_done, what)
      call make_content(seed(i), 0, length)
      if (length > 0) call check(are_equal(b(1:length), c(1:length)), what)
    end do
  end subroutine compare

  subroutine open_again(kind)
    integer, intent(in) :: kind
    writes_left = 0                    ! opening only reads, because it does not know yet what is free
    if (kind == by_password .or. kind == without_key) call open_store(kind, password, 9, is_right, is_done)
    if (kind == by_recovery) call open_store(kind, recovery, 32, is_right, is_done)
    if (kind == by_key) call open_store(kind, key, 32, is_right, is_done)
    writes_left = -1
    call check(is_right, 'the key opens the store')
    call check(is_done, 'the store is whole')
    call compare('content after opening')
  end subroutine open_again

  subroutine propose()                 ! some names at once
    integer :: i, count
    logical :: is_done
    character(len=1) :: text(2), hash(32)
    do i = 1, names
      proposed(i) = seed(i)
    end do
    do count = 0, random(4)
      i = 1 + random(names)
      call give_text(i, text)
      proposed(i) = random(3)*(1 + random(100000))
      if (proposed(i) == 0) then
        call remove_name(text)
      else
        call put(proposed(i), hash, is_done)
        if (.not. is_done) return
        call set_name(text, names_value, hash)
      end if
    end do
  end subroutine propose

  subroutine leave_room()              ! as every program has to that uses the store
    if (room_left() < 80000000) call clean_up(.false.)
  end subroutine leave_room

  subroutine change_some()
    call leave_room()
    if (can_seal() == 1) call waste(random(30))
    call change_names()
  end subroutine change_some

  subroutine change_names()
    logical :: is_done
    integer :: i
    call propose()
    time = time + 1
    call commit(time, is_done)
    call check(is_done, 'commit')
    do i = 1, names
      seed(i) = proposed(i)
    end do
    call compare('content after a change')
  end subroutine change_names

  ! The power goes away during some write. Afterwards either the old or the new state is there, and the new one if it was confirmed
  subroutine interrupt()
    logical :: is_confirmed
    integer(int64) :: before
    integer :: i
    before = change_number
    if (can_seal() == 1) call waste(random(2))       ! then the change needs a pack
    writes_left = 1 + random(4)
    call propose()
    time = time + 1
    call commit(time, is_confirmed)
    i = random(2)
    if (is_confirmed .and. i == 0) call sum_up(time, is_done)
    call cut_power(random(3)*50)
    call open_store(usual, password, 9, is_right, is_done)
    call check(is_right .and. is_done, 'the store opens after a power cut')
    if (is_confirmed) call check(change_number > before .or. .not. is_different(), 'a confirmed change is there')
    if (change_number > before) then
      do i = 1, names
        seed(i) = proposed(i)
      end do
    end if
    call compare('content after a power cut')
  end subroutine interrupt

  subroutine waste(count)              ! values of 1 MiB that no name leads to
    integer, intent(in) :: count
    integer :: i
    character(len=1) :: hash(32)
    do i = 1, count
      wasted = wasted + 1
      call put_number(waste_bytes, 1, wasted)
      call put_value(waste_bytes, hash)
      call check(trouble == 0, 'room for waste')
    end do
  end subroutine waste

  subroutine clean(kept, count, time, is_done)       ! kept: hashes of values that are in use without a name
    character(len=1), intent(in) :: kept(:)
    integer, intent(in) :: count
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    logical :: is_over
    integer :: i
    call begin_cleaning(time, is_done)
    is_over = .not. is_done
    do while (.not. is_over)
      do i = 1, count
        call keep_value(kept(32*i - 31:32*i))
      end do
      call end_round(is_over, is_done)
    end do
  end subroutine clean

  subroutine clean_up(is_cut)          ! sometimes the power goes away meanwhile
    logical, intent(in) :: is_cut
    logical :: is_done
    integer :: before, i, count, at
    integer(int64) :: written
    before = free_regions
    if (is_cut) writes_left = 1 + random(12)
    time = time + 1
    call clean(no_hash, 0, time, is_done)
    call check(is_done .or. writes_left == 0, 'cleaning')
    if (is_done) call check(free_regions >= before .and. room_left() > 80000000, 'cleaning frees regions')
    if (is_done .and. free_regions > before) freed = freed + 1
    if (.not. is_done) then
      call cut_power(50)
      call open_again(usual)
    end if
    writes_left = -1
    call compare('content after cleaning')
    if (.not. is_done) return
    before = free_regions
    call open_again(usual)
    call check(free_regions == before, 'the same regions are free after opening')
    do i = 1, pack_count               ! none that was dropped
      if (p(i)%address > 0) call open_pack_table(i, count, at, written, is_done)
      call check(is_done, 'each pack of the table is there')
    end do
  end subroutine clean_up

  ! A program that has only seen the main folder keeps that one. What lies below it stays as well
  subroutine clean_folders()
    integer, parameter :: length = 5000
    character(len=1) :: text(2), hash(32), small(8), small_hash(32)
    integer :: round, i, dropped
    logical :: is_done
    text(1) = 'f'
    text(2) = 's'
    dropped = 0
    call leave_room()
    call waste(60)
    call make_content(77, 0, length)
    call put_value(b(1:length), hash)
    call put_folder(32768, length, hash)
    call put_folder(16384, 0, hash)
    call put_folder(16384, 0, hash)
    call set_name(text, names_folder, hash)
    time = time + 1
    call commit(time, is_done)
    do round = 1, 3
      call leave_room()
      call waste(60)
      do i = 1, 3000                   ! nothing leads to them
        call put_number(small, 1, 10000*round + i + 0_int64)
        call put_value(small, small_hash)
      end do
      time = time + 1
      call clean(hash, 1, time, is_done)
      call check(is_done, 'cleaning with folders')
      do i = 1, 10000*round + 3000     ! not each time: what stands in the region being written stays
        call put_number(small, 1, i + 0_int64)
        call get_hash(small, small_hash)
        if (i <= 10000 .or. mod(i, 10000) > 3000 .or. mod(i, 10000) == 0) cycle
        if (.not. has_value(small_hash)) dropped = dropped + 1
      end do
      call compare_folder(hash)
      call compare('content after cleaning with folders')
      call open_again(usual)
      call compare_folder(hash)
    end do
    call check(dropped >= 3000, 'the index forgets dropped values')
    call remove_name(text)
    time = time + 1
    call commit(time, is_done)
  end subroutine clean_folders

  subroutine hold()                    ! nobody else gets the region, also after a cleaning has counted anew. Then it is free again
    integer(int64) :: held, other
    integer :: before, count
    logical :: is_done
    call leave_room()
    before = free_regions
    call hold_region(held)
    call check(held > 0 .and. free_regions == before - 1, 'a region for the host')
    call waste(10)
    time = time + 1
    call clean(no_hash, 0, time, is_done)
    call check(is_done, 'cleaning beside it')
    count = 0
    do
      call take_region(other)
      if (other < 0) exit
      count = count + 1
      call check(other /= held, 'it belongs to the host alone')
    end do
    call check(count > 0 .and. free_regions == 0, 'all others are taken')
    call let_go(held)
    call take_region(other)
    call check(other == held, 'the region is free again')
    call open_again(usual)
  end subroutine hold

  subroutine break_off()               ! the host gives up after values have moved
    logical :: is_done, is_over
    character(len=1) :: early(32)
    call leave_room()
    call waste(1)
    call get_hash(waste_bytes, early)
    call waste(100)
    time = time + 1
    call begin_cleaning(time, is_done)
    call check(is_done, 'beginning of a cleaning')
    call end_round(is_over, is_done)
    call check(is_done .and. .not. is_over, 'values move in the first round')
    call check(.not. has_value(early), 'and the index forgets others')
    call give_up_cleaning()
    time = time + 1
    call commit(time, is_done)
    call check(.not. is_done, 'no change after a cleaning that was given up')
    call open_again(usual)
    call check(has_value(early), 'the disk has the state before that cleaning')
  end subroutine break_off

  subroutine put_folder(mode, size, hash)            ! with one entry, that leads to hash. Then hash is that of the folder
    integer, intent(in) :: mode, size
    character(len=1), intent(inout) :: hash(:)
    character(len=1) :: key(1), rest(56)
    logical :: is_done
    key(1) = 'a'
    call put_number(rest, 1, int(mode, int64))
    call put_number(rest, 9, time)
    call put_number(rest, 17, int(size, int64))
    call copy_part(hash, 1, rest, 25, 32)
    call start_map(writer)
    call add_to_map(writer, key, hashed, rest)
    call end_map(writer, hash, is_done)
    call check(is_done, 'a folder')
  end subroutine put_folder

  subroutine compare_folder(hash)
    character(len=1), intent(in) :: hash(:)
    character(len=1) :: next(32)
    integer :: level
    logical :: is_done
    call copy_part(hash, 1, next, 1, 32)
    do level = 1, 3
      call open_map(reader, next, is_done)
      if (is_done) call next_in_map(reader, is_done)
      call check(is_done .and. reader%kind == hashed, 'a folder below the main one')
      call copy_part(reader%rest, 25, next, 1, 32)
    end do
    call read_value(next, 0_int64, c(1:5000), is_done)
    call make_content(77, 0, 5000)
    call check(is_done .and. are_equal(b(1:5000), c(1:5000)), 'a file below the main folder')
  end subroutine compare_folder

  ! A bit changes in a confirmed change that has another one behind it. That is no power cut and must not pass as one
  subroutine lose_change()
    integer(int64) :: before
    call sum_up(time, is_done)
    before = change_number
    do while (change_number < before + 2)            ! removing a name that is not there writes nothing
      call change_names()
    end do
    call hide_log(.true.)
    call open_store(usual, password, 9, is_right, is_done)
    call check(is_right .and. .not. is_done, 'a change that cannot be read is not taken for the end of the log')
    call hide_log(.false.)
    call damage_log()
    call open_store(usual, password, 9, is_right, is_done)
    call check(is_right .and. .not. is_done, 'a damaged log is noticed')
  end subroutine lose_change

  ! A map that leads to so many values that a start record tells the change instead of the log. The marks of cleaning go to the disk
  subroutine add_many()
    integer, parameter :: count = 300000
    character(len=1) :: key(7), text(2), bytes(8), hash(32), root(32)
    integer :: i, turn
    logical :: is_done
    text(1) = 'm'
    text(2) = 'm'
    do turn = 1, 2                     ! the first time the power goes away before the change is confirmed
      call leave_room()
      call start_map(writer)
      do i = 1, count
        call put_number(bytes, 1, 1000000000_int64*turn + i)
        call put_value(bytes, hash)
        call make_key(i, key)
        call add_to_map(writer, key(1:7), hashed, hash)
      end do
      call end_map(writer, root, is_done)
      call check(is_done, 'a map with many values')
      call set_name(text, names_map, root)
      if (turn == 1) writes_left = 3 + random(4)
      time = time + 1
      call commit(time, is_done)
      call check(is_done .eqv. turn == 2, 'a change with many values')
      call cut_power(50)
      call open_again(usual)
      call check((find_name(text) > 0) .eqv. turn == 2, 'a large change is there or not')
      if (turn == 1) cycle
      call wipe(int(random(2)*region_size), 4096)
      call open_again(usual)
      call check(find_name(text) > 0, 'a large change without one of the start records')
    end do
    call clean_up(.false.)
    call open_again(usual)
    call compare_many(root, count)
    call leave_room()
    call wipe(0, 4096)
    call wipe(67108864, 4096)
    call recover_store(usual, password, 9, is_right, is_done)
    call check(is_right .and. is_done, 'recovery with many values')
    call restart(time, is_done)
    call check(is_done, 'the store goes on with many values')
    call open_again(usual)
    call compare_many(root, count)
    call remove_name(text)
    time = time + 1
    call commit(time, is_done)
    call check(is_done, 'many values go')
  end subroutine add_many

  subroutine compare_many(root, count)
    character(len=1), intent(in) :: root(:)
    integer, intent(in) :: count
    character(len=1) :: bytes(8), wanted(8)
    integer :: i
    logical :: is_done
    call open_map(reader, root, is_done)
    do i = 1, count
      if (is_done) call next_in_map(reader, is_done)
      call check(is_done .and. reader%kind == hashed, 'an entry of many')
      if (mod(i, 7) /= 0) cycle
      call read_value(reader%rest(1:32), 0_int64, bytes, is_done)
      call put_number(wanted, 1, 2000000000_int64 + i)
      call check(is_done .and. are_equal(bytes, wanted), 'one of many values')
    end do
  end subroutine compare_many

  subroutine write_twice()             ! at the same place, after what stood there was read
    character(len=1) :: hash(32), check_bytes(32)
    integer(int64) :: address
    integer :: turn
    logical :: is_done
    call leave_room()
    call take_region(address)
    do turn = 1, 2
      call make_content(turn, 0, 100000)
      call write_envelope(for_packs, kind_pack, b(1:100000), address, hash, check_bytes)
      call read_part(address, 100000, kind_pack, 0, 100000, c(1:100000), is_done)
      call check(is_done, 'an envelope at a place that is used again')
      call check(are_equal(b(1:100000), c(1:100000)), 'the new bytes at a place that is used again')
    end do
  end subroutine write_twice

  ! What only the older start record needs stays until there are two newer ones. Here each one gets a region of its own
  subroutine lose_start()
    integer :: turn, rounds, i, j
    logical :: is_done
    rounds = 2
    if (can_seal() == 1) rounds = 8
    do turn = 1, rounds
      call leave_room()
      do i = 1, 3
        call change_names()
        call continue_behind(for_index, 0_int64)
        call sum_up(time, is_done)
        call check(is_done, 'start record in a new region')
      end do
      if (mod(turn, 4) < 2) then       ! opening tells what the older one needs as well
        call open_again(usual)
        if (can_seal() == 1) call waste(80)
      end if
      call change_names()
      call wipe(int(mod(turn, 2)*region_size), 4096)
      call open_again(usual)
      call sum_up(time, is_done)       ! both are there again
      call change_names()
      call sum_up(time, is_done)
      call check(is_done, 'two new start records')
    end do
    call leave_room()
    do i = 1, 4                        ! the first region has an index file and little else. Then no start record is there any more
      if (i <= 2) call continue_behind(for_index, 0_int64)
      if (i <= 2) call waste(1)
      call sum_up(time, is_done)
      call check(is_done, 'start record after start record')
    end do
    call clean_up(.false.)
    do i = 1, size(values_index%r)     ! they need little room, so all of them move to the present region
      do j = values_index%r(i)%first, values_index%r(i)%first + values_index%r(i)%count - 1
        call check(is_being_written(region_of(values_index%f(values_index%list(j))%address) + 1), 'cleaning moves index files')
      end do
    end do
  end subroutine lose_start

  subroutine fail_quietly()            ! cleaning notices before the state before it is lost
    integer :: turn, i
    logical :: is_done
    do turn = 1, 3
      call leave_room()
      call waste(100)
      do i = 1, 3
        call change_names()
      end do
      call sum_up(time, is_done)
      call check(is_done, 'start record')
      damaged_kind = kind_index
      call clean(no_hash, 0, time, is_done)
      call check(.not. is_done .or. damaged_kind > 0, 'cleaning notices what the disk did wrong')
      damaged_kind = 0
      call open_again(usual)
      call clean_up(.false.)           ! which reads all
    end do
  end subroutine fail_quietly

  ! Both start records are gone, and with them the way to all index files
  subroutine recover()
    logical :: is_done
    integer :: round, i
    do round = 1, 3
      call leave_room()
      do i = 1, 3
        call change_names()
      end do
      if (round == 2) call sum_up(time, is_done)
      call wipe(0, 4096)
      call wipe(67108864, 4096)
      call open_store(usual, password, 9, is_right, is_done)
      call check(is_right .and. .not. is_done, 'without start records the store does not open')
      call recover_store(usual, password, 9, is_right, is_done)
      call check(is_right .and. is_done, 'recovery finds names')
      call compare('content after recovery')
      time = time + 1
      call restart(time, is_done)
      call check(is_done, 'the store goes on after recovery')
      call open_again(usual)
      call change_names()
    end do
  end subroutine recover

  ! Values that stand in the changes themselves, more than a pack takes. Opening reads them all again and must write nothing
  subroutine fill_log()
    integer, parameter :: count = 60, length = 300000
    character(len=1) :: text(2), hash(32), found(100)
    integer :: i, turn, found_length, kind
    integer(int64) :: at
    logical :: is_done
    call leave_room()
    call sum_up(time, is_done)
    text(1) = 'l'
    do turn = 1, 2                     ! the second time behind what the first opening left
      do i = 1, count
        call make_content(200000*turn + i, 0, length)
        call put_value(b(1:length), hash)
        text(2) = achar(32 + i)
        call set_name(text, names_value, hash)
        time = time + 1
        call commit(time, is_done)
        call check(is_done, 'one of many small changes')
      end do
      call open_again(usual)
      do i = 1, count
        text(2) = achar(32 + i)
        call name_at(find_name(text), found, found_length, kind, hash, at)
        call read_value(hash, 0_int64, c(1:length), is_done)
        call check(is_done, 'a value of many small changes')
        call make_content(200000*turn + i, 0, length)
        call check(are_equal(b(1:length), c(1:length)), 'bytes of many small changes')
      end do
    end do
    do i = 1, count
      text(2) = achar(32 + i)
      call remove_name(text)
    end do
    call sum_up(time, is_done)
  end subroutine fill_log

  subroutine reorder()                 ! the change reaches the disk and the pack before it does not, if nobody makes the disk wait
    logical :: is_done
    character(len=1) :: text(2), hash(32)
    call sum_up(time, is_done)
    call make_content(1, 0, 800000)
    call put_value(b(1:800000), hash)
    text(1) = 'x'
    text(2) = 'x'
    call set_name(text, names_value, hash)
    writes_left = 2
    call commit(time, is_done)
    call cut_power(-1)
    call open_again(usual)
  end subroutine reorder

  function is_different() result(r)
    logical :: r
    integer :: i
    r = .false.
    do i = 1, names
      if (seed(i) /= proposed(i)) r = .true.
    end do
  end function is_different

  subroutine compare_large()           ! parts of a value of several pieces
    integer :: i, at, length
    integer(int64) :: total
    logical :: is_done
    character(len=1) :: hash(32)
    type(value_place) :: place
    call make_content(4711, 0, 5000000)
    call start_value(5000000_int64)
    call add_to_value(b(1:5000000))
    call end_value(hash, is_done)
    call check(is_done, 'a large value')
    total = value_size(hash)
    call check(total == 5000000, 'size of a large value')
    call find_value(hash, place, is_done)
    call check(is_done .and. place%kind == kind_pieces, 'a large value has pieces')
    do i = 1, 40
      at = random(5000000)
      length = min(1 + random(300000), 5000000 - at)
      call read_value(hash, int(at, int64), c(1:length), is_done)
      call check(is_done, 'part of a large value')
      call check(are_equal(c(1:length), b(at + 1:at + length)), 'bytes of a large value')
    end do
    call read_value(hash, 4999999_int64, c(1:2), is_done)
    call check(.not. is_done, 'nothing is behind the end')
  end subroutine compare_large

  subroutine count_reads()             ! a page here and there costs little, a whole value few questions
    integer, parameter :: total = 4000000, step = 65536
    character(len=1) :: hash(32), text(2)
    integer :: at, length
    logical :: is_done
    call random_bytes(b(1:total))                    ! nothing to compress, which would join what stands together
    call put_value(b(1:total), hash)
    call give_text(names + 1, text)
    call set_name(text, names_value, hash)
    call commit(time, is_done)
    call check(is_done, 'a value to count with')
    call forget_blocks()
    bytes_read = 0
    call read_value(hash, 3000000_int64, c(1:4096), is_done)
    call check(is_done .and. are_equal(c(1:4096), b(3000001:3004096)), 'a page of a value')
    call check(bytes_read <= 400000, 'a page reads only what stands around it')
    call forget_blocks()
    reads = 0
    do at = 0, total - 1, step
      length = min(step, total - at)
      call read_value(hash, int(at, int64), c(1:length), is_done)
      call check(is_done .and. are_equal(c(1:length), b(at + 1:at + length)), 'a value from the start')
    end do
    call check(reads <= 20, 'a value from the start comes in large runs')
    call remove_name(text)
    call commit(time, is_done)
    call check(is_done, 'nothing is left to count')
  end subroutine count_reads

  subroutine compare_map()
    integer, parameter :: count = 20000
    character(len=1) :: key(7), rest(8), root(32), other(32)
    integer :: i, j, m, first, turn
    logical :: is_done
    do turn = 1, 3                     ! an empty map, one entry, many
      m = 0
      if (turn == 2) m = 1
      if (turn == 3) m = count
      call start_map(writer)
      do i = 1, m
        call make_key(i, key)
        call put_number(rest, 1, int(i, int64)*i)
        call add_to_map(writer, key(1:7), inline, rest(1:8))
      end do
      call end_map(writer, root, is_done)
      call check(is_done, 'map')
      call open_map(reader, root, is_done)
      call check(is_done, 'map is there')
      do i = 1, m
        call next_in_map(reader, is_done)
        call check(is_done .and. reader%key_length == 7 .and. reader%kind == inline .and. reader%rest_length == 8, 'entry')
        first = 0
        do j = 2, 7
          first = 10*first + ichar(reader%key(j)) - 48
        end do
        call check(first == i, 'order of the map')
        call put_number(other, 1, int(i, int64)*i)
        call check(are_equal(other(1:8), reader%rest(1:8)), 'value of an entry')
      end do
      call next_in_map(reader, is_done)
      call check(is_done .and. reader%kind == -1, 'end of the map')
      do i = 0, m + 1                  ! 0 and m + 1 are not in the map
        if (mod(i, 41) > 0 .and. i <= m) cycle
        call find_from(root, i, m)
      end do
    end do
  end subroutine compare_map

  subroutine find_from(root, i, m)     ! key i and the one that follows, then what follows a longer key
    character(len=1), intent(in) :: root(:)
    integer, intent(in) :: i, m
    character(len=1) :: key(8), wanted(7)
    integer :: turn, j, next
    logical :: is_done
    call make_key(i, key)
    key(8) = 'a'
    do turn = 0, 1
      call open_map_at(reader, root, key(1:7 + turn), is_done)
      next = max(1, i + turn)
      do j = next, min(m, next + 1)
        if (is_done) call next_in_map(reader, is_done)
        call make_key(j, wanted)
        call check(is_done .and. reader%key_length == 7, 'an entry behind a key')
        call check(are_equal(reader%key(1:7), wanted), 'the first entry behind a key')
      end do
      if (next + 1 < m) cycle
      if (is_done) call next_in_map(reader, is_done)
      call check(is_done .and. reader%kind == -1, 'nothing is behind the last key')
    end do
  end subroutine find_from

  subroutine make_key(i, key)
    integer, intent(in) :: i
    character(len=1), intent(inout) :: key(:)
    integer :: j, n
    key(1) = 'k'
    n = i
    do j = 7, 2, -1
      key(j) = achar(48 + mod(n, 10))
      n = n/10
    end do
  end subroutine make_key
end program test_store
