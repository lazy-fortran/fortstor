! A store on a bare disk: names for values and maps that change together or not at all, and are there again after a power cut.
! A change goes to the log and is confirmed when the disk has it. From time to time a start record sums up all changes before it.
! See FORMAT.md.
module store
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk, write_disk, flush_disk, random_bytes, disk_bytes
  use byte_numbers, only: number_at, put_number, copy_part, clear_part, are_equal
  use envelopes, only: envelope, stored_size, unit, kind_pack, kind_index, kind_change, kind_start
  use regions, only: region_size, region_count, open_regions, take_all_regions, clear_marks, mark_region, take_region, &
                     continue_behind
  use packs, only: p, pack_count, open_packs, close_pack_gaps, forget_packs, add_pack, set_domain_key, read_envelope, read_header
  use values, only: v, value_count, open_values, forget_values, value_hash, put_value, put_record, kind_pieces, close_value_gaps, &
                    write_pack, write_envelope, content, first_pending, make_index, add_index, add_pack_values, trouble, &
                    trouble_disk, trouble_full, trouble_damage, hash_pack, content_length, pack_room
  use maps, only: start_map, add_to_map, end_map, open_map, next_in_map, removed, inline, key_limit, rest_limit, entry_size, &
                  put_map_entry
  use key_pages, only: write_keys, open_keys
  implicit none
  private
  public :: make_store, open_store, set_name, remove_name, find_name, name_count, name_at, commit, sum_up, renew, close_gaps
  public :: change_number, index_entries, recover_store, go_on_after_recovery
  public :: names_value, names_map, names_folder, name_limit

  integer, parameter :: names_value = 1, names_map = 2, names_folder = 3             ! what a name leads to
  integer, parameter :: item_value = 1, item_pack = 2, item_name = 4, item_goes_on = 5, item_list = 6
  integer, parameter :: name_limit = 1000, name_length = 100
  integer, parameter :: change_room = 1048576, inline_room = 524288                  ! more goes into packs
  integer, parameter :: index_limit = 96
  integer :: index_entries = 150000                  ! values in one index file. Tests take fewer
  integer(int64), parameter :: log_part = 33554432_int64         ! a start record follows when the log has so many bytes

  type :: name_entry
    character(len=1) :: text(name_length)
    integer :: length
    integer :: kind                    ! 0: removed
    character(len=1) :: hash(32)
    integer(int64) :: count, time      ! number of the change
    logical :: is_new                  ! not in the log yet
  end type name_entry
  type(name_entry) :: name(name_limit) ! sorted
  integer :: name_count = 0

  integer(int64) :: change_number = 0  ! the last one
  character(len=1) :: last_check(32)   ! its key check
  integer(int64) :: log_at = 0         ! address of the next change
  character(len=1), allocatable :: change(:)
  integer :: change_length, items
  integer :: first_unlogged = 1        ! values from here on are not in the log
  integer :: logged_packs = 0
  integer :: first_unindexed = 1

  integer :: start_place = 0           ! of the newer start record, 0 or 1
  integer :: index_count(2) = [0, 0]   ! of the start record at each place
  integer(int64) :: index_address(192) ! 96 for each place
  character(len=1) :: index_hash(6144)
  integer, parameter :: recent = 65536
  integer(int64) :: recent_number(recent), recent_address(recent)          ! of the changes that recovery finds
  integer(int64) :: best_start = 0     ! number of the newest start record that recovery finds, and its map of names
  character(len=1) :: best_root(32)
  integer, parameter :: part_size = 1048576
  character(len=1), allocatable :: part(:)
  integer(int64) :: start_log(2) = [0, 0]                        ! region of the log
  character(len=1) :: page(unit)

contains

  ! ------ Names

  function is_before(a, text) result(r)              ! name a stands before the text
    integer, intent(in) :: a
    character(len=1), intent(in) :: text(:)
    logical :: r
    integer :: i
    do i = 1, min(name(a)%length, size(text))
      r = ichar(name(a)%text(i)) < ichar(text(i))
      if (name(a)%text(i) /= text(i)) return
    end do
    r = name(a)%length < size(text)
  end function is_before

  function place_for(text) result(n)   ! of the first name that is not before it
    character(len=1), intent(in) :: text(:)
    integer :: n
    n = 1
    do while (n <= name_count)
      if (.not. is_before(n, text)) return
      n = n + 1
    end do
  end function place_for

  function find_name(text) result(n)   ! 0 if there is none
    character(len=1), intent(in) :: text(:)
    integer :: n
    n = place_for(text)
    if (n > name_count) n = 0
    if (n == 0) return
    if (name(n)%length /= size(text)) n = 0
    if (n == 0) return
    if (.not. are_equal(text, name(n)%text(1:size(text))) .or. name(n)%kind == 0) n = 0
  end function find_name

  subroutine name_at(n, text, length, kind, hash, time)
    integer, intent(in) :: n
    character(len=1), intent(inout) :: text(:), hash(:)
    integer, intent(out) :: length, kind
    integer(int64), intent(out) :: time
    length = name(n)%length
    kind = name(n)%kind
    time = name(n)%time
    call copy_part(name(n)%text, 1, text, 1, length)
    call copy_part(name(n)%hash, 1, hash, 1, 32)
  end subroutine name_at

  subroutine enter_name(text, kind, hash, count, time, is_new)
    character(len=1), intent(in) :: text(:), hash(:)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: count, time
    logical, intent(in) :: is_new
    integer :: n, i
    logical :: is_there
    n = place_for(text)
    is_there = n <= name_count
    if (is_there) is_there = name(n)%length == size(text)
    if (is_there) is_there = are_equal(text, name(n)%text(1:size(text)))
    if (.not. is_there) then
      if (name_count == name_limit .or. size(text) > name_length) then
        trouble = trouble_full
        return
      end if
      do i = name_count, n, -1
        name(i + 1) = name(i)
      end do
      name_count = name_count + 1
      name(n)%length = size(text)
      call copy_part(text, 1, name(n)%text, 1, size(text))
    end if
    name(n)%kind = kind
    call copy_part(hash, 1, name(n)%hash, 1, 32)
    name(n)%count = count
    name(n)%time = time
    name(n)%is_new = is_new
  end subroutine enter_name

  subroutine set_name(text, kind, hash)              ! it takes effect with commit
    character(len=1), intent(in) :: text(:), hash(:)
    integer, intent(in) :: kind
    call enter_name(text, kind, hash, 0_int64, 0_int64, .true.)
  end subroutine set_name

  subroutine remove_name(text)
    character(len=1), intent(in) :: text(:)
    character(len=1) :: hash(32)
    call clear_part(hash, 1, 32)
    if (find_name(text) > 0) call enter_name(text, 0, hash, 0_int64, 0_int64, .true.)
  end subroutine remove_name

  subroutine forget_removed()          ! a store of one place needs no traces of them behind a start record
    integer :: i, n
    n = 0
    do i = 1, name_count
      if (name(i)%kind == 0) cycle
      n = n + 1
      if (n < i) name(n) = name(i)
    end do
    name_count = n
  end subroutine forget_removed

  ! ------ Changes

  subroutine start_change(time)
    integer(int64), intent(in) :: time
    call clear_part(change, 1, 64)
    call put_number(change, 1, change_number + 1)
    call put_number(change, 9, time)
    call copy_part(last_check, 1, change, 17, 32)
    call put_number(change, 49, 1_int64)
    change_length = 64
    items = 0
  end subroutine start_change

  subroutine add_item(kind, length)    ! its bytes stand behind change(change_length + 16)
    integer, intent(in) :: kind, length
    integer :: behind
    call put_number(change, change_length + 1, int(kind, int64))
    call put_number(change, change_length + 9, int(length, int64))
    behind = change_length + 16 + (length + 7)/8*8
    call clear_part(change, change_length + 16 + length + 1, behind)
    change_length = behind
    items = items + 1
  end subroutine add_item

  subroutine write_change()
    character(len=1) :: hash(32)
    logical :: is_done
    call put_number(change, 57, int(items, int64))
    call write_envelope(kind_change, change(1:change_length), change_length, log_at, hash, last_check)
    if (trouble == 0) call flush_disk(is_done)
    if (trouble == 0 .and. .not. is_done) trouble = trouble_disk
    if (trouble /= 0) return
    log_at = log_at + stored_size(change_length)
    change_number = change_number + 1
  end subroutine write_change

  ! All new names, with the values they need. Afterwards a power cut does not touch them. is_done is false if there is trouble
  subroutine commit(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: i, n, sum, at
    character(len=1) :: rest(40)
    n = 0
    do i = 1, name_count
      if (name(i)%is_new) n = n + 1
    end do
    is_done = trouble == 0
    if (n == 0 .or. .not. is_done) return
    sum = 0
    do i = max(first_unlogged, first_pending), value_count
      if (v(i)%pack == 0) sum = sum + 24 + v(i)%size
      if (sum > inline_room) exit
    end do
    if (sum > inline_room) call write_pack()
    is_done = trouble == 0
    if (.not. is_done) return
    call start_change(time)
    if (pack_count > logged_packs) then
      call flush_disk(is_done)                       ! what a change relies on is there before it
      if (.not. is_done) trouble = trouble_disk
      if (.not. is_done) return
      do i = logged_packs + 1, pack_count
        call copy_part(p(i)%hash, 1, change, change_length + 17, 32)
        call put_number(change, change_length + 49, p(i)%address)
        call add_item(item_pack, 40)
      end do
    end if
    do i = max(first_unlogged, first_pending), value_count
      if (v(i)%pack /= 0) cycle
      at = change_length + 16
      if (v(i)%kind == kind_pieces) then             ! the hash of a list is not that of its bytes
        call value_hash(i, change(at + 1:at + 32))
        call copy_part(content, v(i)%position + 1, change, at + 33, v(i)%size)
        call add_item(item_list, 32 + v(i)%size)
      else
        call copy_part(content, v(i)%position + 1, change, at + 1, v(i)%size)
        call add_item(item_value, v(i)%size)
      end if
    end do
    do i = 1, name_count
      if (.not. name(i)%is_new) cycle
      call put_number(rest, 1, int(name(i)%kind, int64))
      call copy_part(name(i)%hash, 1, rest, 9, 32)
      n = 40
      if (name(i)%kind == 0) n = 0
      call put_map_entry(change, change_length + 16, name(i)%text(1:name(i)%length), min(1, name(i)%kind), rest(1:n))
      call add_item(item_name, entry_size(name(i)%text(1:name(i)%length), rest(1:n)))
      name(i)%count = change_number + 1
      name(i)%time = time
    end do
    call write_change()
    is_done = trouble == 0
    if (.not. is_done) return
    do i = 1, name_count
      name(i)%is_new = .false.
    end do
    first_unlogged = value_count + 1
    logged_packs = pack_count
    if (mod(log_at, region_size) > log_part) call write_start(time, is_done)
  end subroutine commit

  subroutine sum_up(time, is_done)     ! commits and writes a start record, so that the next opening is quick
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    call commit(time, is_done)
    if (is_done) call write_start(time, is_done)
  end subroutine sum_up

  ! ------ Start records

  subroutine renew(time, is_done)      ! both start records and the index files, after values have moved
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    first_unindexed = 1
    call write_start(time, is_done)
    if (is_done) call check_start(start_place + 1, is_done)
    if (is_done) call start_change(time)
    if (is_done) call write_change()   ! an empty one, as the number tells which record is newer
    if (is_done) call write_start(time, is_done)
  end subroutine renew

  ! The values and packs that are left get the numbers from 1 on, when all stand in packs and index files. place(n) becomes the new
  ! number of value n, 0 if it was dropped
  subroutine close_gaps(place)
    integer, intent(inout) :: place(:)
    integer :: i
    call close_pack_gaps(place)
    do i = 1, value_count
      if (v(i)%pack > 0) v(i)%pack = place(v(i)%pack)
    end do
    call close_value_gaps(place)
    first_unindexed = value_count + 1
    first_unlogged = value_count + 1
    logged_packs = pack_count
  end subroutine close_gaps

  ! Reads what was written, before the other record goes, which still leads to the state before
  subroutine check_start(place, is_done)
    integer, intent(in) :: place
    logical, intent(out) :: is_done
    type(envelope) :: e
    integer :: i
    call read_envelope((place - 1)*region_size, kind_start, e, page, is_done)
    if (is_done) is_done = number_at(page, 1) == change_number .and. number_at(page, 81) == index_count(place)
    do i = 1, index_count(place)
      if (is_done) call read_envelope(index_address(index_slot(place, i)), kind_index, e, content, is_done)
      if (is_done) is_done = number_at(content, 1) >= 1 .and. number_at(content, 9) >= 1
    end do
    if (.not. is_done) trouble = trouble_damage
  end subroutine check_start

  subroutine write_start(time, is_done)              ! all names are committed
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: i, new, first
    integer(int64) :: place
    character(len=1) :: root(32), rest(56), hash(32), check(32)
    call forget_removed()
    call start_map()
    do i = 1, name_count
      call put_number(rest, 1, int(name(i)%kind, int64))
      call copy_part(name(i)%hash, 1, rest, 9, 32)
      call put_number(rest, 41, name(i)%count)
      call put_number(rest, 49, name(i)%time)
      if (name(i)%kind > 0) call add_to_map(name(i)%text(1:name(i)%length), inline, rest)
    end do
    call end_map(root, is_done)
    if (is_done) call write_pack()
    new = 2 - start_place                            ! the other place
    call take_over_indices(new)
    first = first_unindexed
    do while (first <= value_count .and. trouble == 0)
      call write_index(new, first, min(value_count, first + index_entries - 1))
      first = first + index_entries
    end do
    if (mod(log_at, region_size) > log_part .and. trouble == 0) call move_log(time)
    if (trouble == 0) call flush_disk(is_done)
    if (trouble == 0 .and. .not. is_done) trouble = trouble_disk
    is_done = trouble == 0
    if (.not. is_done) return
    call clear_part(page, 1, unit)
    call put_number(page, 1, change_number)
    call copy_part(last_check, 1, page, 9, 32)
    call copy_part(root, 1, page, 41, 32)
    call put_number(page, 73, log_at)
    call put_number(page, 81, int(index_count(new), int64))
    do i = 1, index_count(new)
      call copy_part(index_hash, index_slot(new, i)*32 - 31, page, 49 + 40*i, 32)
      call put_number(page, 81 + 40*i, index_address(index_slot(new, i)))
    end do
    place = -1                         ! a copy among the packs, which only recovery looks for
    call write_envelope(kind_start, page, 88 + 40*index_count(new), place, hash, check)
    place = (new - 1)*region_size
    call write_envelope(kind_start, page, 88 + 40*index_count(new), place, hash, check)
    if (trouble == 0) call flush_disk(is_done)
    if (trouble == 0 .and. .not. is_done) trouble = trouble_disk
    is_done = trouble == 0
    if (.not. is_done) return
    start_place = new - 1
    start_log(new) = log_at
    first_unindexed = value_count + 1
    first_unlogged = value_count + 1
    logged_packs = pack_count
    call mark_all()
  end subroutine write_start

  function index_slot(place, i) result(r)
    integer, intent(in) :: place, i
    integer :: r
    r = (place - 1)*index_limit + i
  end function index_slot

  subroutine take_over_indices(new)    ! or begin again with all values if there are too many
    integer, intent(in) :: new
    integer :: i, old
    old = 3 - new
    index_count(new) = 0
    if (index_count(old) + (value_count - first_unindexed)/index_entries + 1 > index_limit - 6) first_unindexed = 1
    if (first_unindexed == 1) return
    index_count(new) = index_count(old)
    do i = 1, index_count(old)
      index_address(index_slot(new, i)) = index_address(index_slot(old, i))
      call copy_part(index_hash, index_slot(old, i)*32 - 31, index_hash, index_slot(new, i)*32 - 31, 32)
    end do
  end subroutine take_over_indices

  subroutine write_index(place, first, last)
    integer, intent(in) :: place, first, last
    character(len=1) :: hash(32), check(32)
    integer(int64) :: address
    integer :: length
    if (index_count(place) == index_limit) trouble = trouble_full
    if (trouble /= 0) return
    call make_index(first, last, length)
    if (length == 0) return
    address = -1
    call write_envelope(kind_index, content(1:length), length, address, hash, check)
    index_count(place) = index_count(place) + 1
    index_address(index_slot(place, index_count(place))) = address
    call copy_part(hash, 1, index_hash, index_slot(place, index_count(place))*32 - 31, 32)
  end subroutine write_index

  ! The log goes on in a free region. Whoever starts from the older record finds the way by the last change here
  subroutine move_log(time)
    integer(int64), intent(in) :: time
    integer(int64) :: address
    call take_region(address)
    if (address == -1) trouble = trouble_full
    if (trouble /= 0) return
    call start_change(time)
    call put_number(change, change_length + 17, address)
    call add_item(item_goes_on, 8)
    call write_change()
    log_at = address
  end subroutine move_log

  subroutine mark_all()                ! the regions that something needs
    integer :: i, place
    call clear_marks()
    do i = 1, pack_count
      if (p(i)%address > 0) call mark_region(p(i)%address)
    end do
    do place = 1, 2
      call mark_region(start_log(place))
      do i = 1, index_count(place)
        call mark_region(index_address(index_slot(place, i)))
      end do
    end do
    call mark_region(log_at)
  end subroutine mark_all

  ! ------ Opening

  subroutine take_memory()
    integer(int64) :: limit
    call open_regions()
    trouble = 0
    if (allocated(change)) then
      call forget_values()
      call forget_packs()
      return
    end if
    limit = min(2000000_int64, max(20000_int64, disk_bytes()/8192))
    allocate (change(change_room + 65536))
    call open_values(int(limit))
    call open_packs(int(limit/8))
  end subroutine take_memory

  subroutine make_store(password, length, recovery, time, is_done)                   ! what was on the disk is lost
    character(len=1), intent(in) :: password(:), recovery(:)
    integer, intent(in) :: length
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    character(len=1) :: key(32)
    call take_memory()
    is_done = region_count >= 6
    if (.not. is_done) return
    call clear_part(page, 1, unit)
    call write_disk(0_int64, page, is_done)          ! no old start record may count
    if (is_done) call write_disk(region_size, page, is_done)
    if (is_done) call flush_disk(is_done)
    if (.not. is_done) return
    call random_bytes(key)
    call set_domain_key(key)
    call write_keys(password, length, recovery, key, is_done)
    if (.not. is_done) return
    name_count = 0
    change_number = 0
    index_count(1) = 0
    index_count(2) = 0
    first_unindexed = 1
    call clear_part(last_check, 1, 32)
    call take_region(log_at)
    start_log(1) = log_at
    start_log(2) = log_at
    start_place = 1
    call write_start(time, is_done)
  end subroutine make_store

  subroutine open_store(kind, secret, length, is_right, is_done) ! kind: by_password, by_recovery or by_key
    integer, intent(in) :: kind, length
    character(len=1), intent(in) :: secret(:)
    logical, intent(out) :: is_right, is_done        ! is_done is false if something is damaged
    character(len=1) :: key(32), root(32)
    integer(int64) :: count(2), last_end
    integer :: place, i
    logical :: is_there
    is_done = .false.
    call take_memory()
    call open_keys(kind, secret, length, key, is_right)
    if (.not. is_right) return
    call set_domain_key(key)
    call take_all_regions()
    do place = 1, 2
      call read_start(place, count(place))
    end do
    is_done = max(count(1), count(2)) >= 0
    if (.not. is_done) return
    start_place = 0
    if (count(2) > count(1)) start_place = 1
    place = start_place + 1
    call read_start(place, count(place))
    change_number = count(place)
    call copy_part(page, 9, last_check, 1, 32)
    call copy_part(page, 41, root, 1, 32)
    log_at = number_at(page, 73)
    last_end = 0
    do i = 1, index_count(place)
      call add_index(index_address(index_slot(place, i)), last_end, is_done)
      if (.not. is_done) return
    end do
    first_unindexed = value_count + 1
    name_count = 0
    call read_names(root, is_done)
    if (.not. is_done) return
    is_there = .true.
    do while (is_there .and. is_done)
      call read_change(last_end, is_there, is_done)
    end do
    if (last_end > 0) call continue_behind(last_end)
    call mark_all()
    if (is_done) call look_for_later()
    is_done = is_done .and. trouble == 0
    first_unlogged = value_count + 1
    logged_packs = pack_count
  end subroutine open_store

  ! Opens a store whose start records, index files or log are damaged. Every place of the disk is looked at. Packs tell their values
  ! themselves, and of each name the latest change counts. Writes nothing
  subroutine recover_store(kind, secret, length, is_right, is_done)
    integer, intent(in) :: kind, length
    character(len=1), intent(in) :: secret(:)
    logical, intent(out) :: is_right, is_done        ! is_done is false if there is no name
    character(len=1) :: key(32)
    integer(int64) :: at
    integer :: place, i
    call take_memory()
    is_done = .false.
    call open_keys(kind, secret, length, key, is_right)
    if (.not. is_right) return
    call set_domain_key(key)
    call take_all_regions()
    name_count = 0
    change_number = 0
    best_start = 0
    if (.not. allocated(part)) allocate (part(part_size))
    do i = 1, recent
      recent_number(i) = 0
    end do
    do i = 1, region_count
      call look_at_region((i - 1)*region_size)
    end do
    if (best_start > 0) call read_names(best_root, is_done)      ! names that have not changed for long stand only there
    change_number = max(change_number, best_start)
    do i = 0, recent - 1               ! the latest first. What does not fit in memory any more stands in packs
      at = change_number - i
      if (at < 1) exit
      if (is_done .and. at <= best_start) exit       ! the map has them. A name removed before it would come back
      place = int(mod(at, int(recent, int64))) + 1
      if (recent_number(place) == at) call take_old_change(recent_address(place))
    end do
    is_done = name_count > 0
  end subroutine recover_store

  subroutine look_at_region(start)
    integer(int64), intent(in) :: start
    integer(int64) :: at, first
    integer :: kind, length, i
    logical :: is_there
    at = start
    first = -part_size
    do while (at < start + region_size)
      if (at >= first + part_size) then
        first = at/part_size*part_size
        call read_disk(first, part, is_there)
        if (.not. is_there) call clear_part(part, 1, part_size)
      end if
      i = int(at - first)
      kind = 0
      if (part(i + 1) == 'f' .and. part(i + 7) == '1') kind = int(iand(number_at(part, i + 9), 7_int64))
      length = 0
      if (kind == kind_pack) call take_found_pack(at, length)
      if (kind == kind_change) call take_found_change(at, length)
      if (kind == kind_start) call take_found_start(at, length)
      at = at + max(unit, length)
    end do
  end subroutine look_at_region

  subroutine take_found_pack(at, length)             ! length stays 0 if there is none
    integer(int64), intent(in) :: at
    integer, intent(inout) :: length
    type(envelope) :: e
    character(len=1) :: hash(32)
    integer :: n
    logical :: is_there
    call read_header(at, kind_pack, e, is_there)
    if (.not. is_there) return
    length = stored_size(e%size)
    call hash_pack(at, e%size, hash, is_there)
    n = 0
    if (is_there) call add_pack(at, e%size, hash, n)
    if (n > 0) call add_pack_values(n, is_there)
  end subroutine take_found_pack

  subroutine take_found_change(at, length)
    integer(int64), intent(in) :: at
    integer, intent(inout) :: length
    type(envelope) :: e
    integer(int64) :: number
    integer :: place
    logical :: is_there
    call read_envelope(at, kind_change, e, change, is_there)
    if (is_there) is_there = e%size >= 64
    if (.not. is_there) return
    length = stored_size(e%size)
    number = number_at(change, 1)
    change_number = max(change_number, number)
    place = int(mod(number, int(recent, int64))) + 1
    if (number <= recent_number(place)) return
    recent_number(place) = number
    recent_address(place) = at
  end subroutine take_found_change

  subroutine take_found_start(at, length)
    integer(int64), intent(in) :: at
    integer, intent(inout) :: length
    type(envelope) :: e
    logical :: is_there
    call read_envelope(at, kind_start, e, page, is_there)
    if (is_there) is_there = e%size >= 88
    if (.not. is_there) return
    length = stored_size(e%size)
    if (number_at(page, 1) <= best_start) return
    best_start = number_at(page, 1)
    call copy_part(page, 41, best_root, 1, 32)
  end subroutine take_found_start

  function count_of(text) result(r)    ! number of the change that a name has, also a removed one. -1: it was never there
    character(len=1), intent(in) :: text(:)
    integer(int64) :: r
    integer :: n
    r = -1
    n = place_for(text)
    if (n > name_count) return
    if (name(n)%length /= size(text)) return
    if (are_equal(text, name(n)%text(1:size(text)))) r = name(n)%count
  end function count_of

  subroutine take_old_change(address)
    integer(int64), intent(in) :: address
    type(envelope) :: e
    integer :: i, at, length, kind, n
    logical :: is_there
    call read_envelope(address, kind_change, e, change, is_there)
    if (.not. is_there) return
    at = 64
    do i = 1, int(number_at(change, 57))
      if (at + 16 > e%size) return
      kind = int(number_at(change, at + 1))
      length = int(number_at(change, at + 9))
      at = at + 16
      if (length < 0 .or. at + length > e%size) return
      if (kind == item_value .or. kind == item_list) then
        if (content_length + length + 8 <= pack_room) call put_logged(kind, at, length, n)
      end if
      if (kind == item_name) then
        is_there = count_of(change(at + 17:at + 16 + int(iand(number_at(change, at + 1), 65535_int64)))) >= number_at(change, 1)
        if (.not. is_there) call take_name(at, number_at(change, 1), is_there)
      end if
      at = at + (length + 7)/8*8
    end do
  end subroutine take_old_change

  subroutine go_on_after_recovery(time, is_done)     ! writes new index files, start records and a new log. No pack is touched
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: i
    call clear_part(last_check, 1, 32)
    index_count(1) = 0
    index_count(2) = 0
    call clear_marks()
    do i = 1, pack_count
      if (p(i)%address > 0) call mark_region(p(i)%address)
    end do
    call take_region(log_at)
    is_done = log_at > 0
    if (.not. is_done) return
    start_log(1) = log_at
    start_log(2) = log_at
    start_place = 0
    call renew(time, is_done)
  end subroutine go_on_after_recovery

  subroutine read_start(place, count)  ! into page. count is -1 if it is not valid
    integer, intent(in) :: place
    integer(int64), intent(out) :: count
    type(envelope) :: e
    integer :: i
    logical :: is_valid
    call read_envelope((place - 1)*region_size, kind_start, e, page, is_valid)
    if (is_valid) is_valid = e%size >= 88
    if (is_valid) is_valid = number_at(page, 81) >= 0 .and. 88 + 40*number_at(page, 81) == e%size
    count = -1
    index_count(place) = 0
    start_log(place) = 0
    if (.not. is_valid) return
    count = number_at(page, 1)
    start_log(place) = number_at(page, 73)
    index_count(place) = int(number_at(page, 81))
    do i = 1, index_count(place)
      call copy_part(page, 49 + 40*i, index_hash, index_slot(place, i)*32 - 31, 32)
      index_address(index_slot(place, i)) = number_at(page, 81 + 40*i)
    end do
  end subroutine read_start

  subroutine read_names(root, is_done)
    character(len=1), intent(in) :: root(:)
    logical, intent(out) :: is_done
    character(len=1) :: key(key_limit), rest(rest_limit)
    integer :: length, kind, rest_length
    call open_map(root, is_done)
    do while (is_done)
      call next_in_map(key, length, kind, rest, rest_length, is_done)
      if (.not. is_done .or. kind == -1) return
      is_done = kind == inline .and. rest_length == 56
      if (is_done) call enter_name(key(1:length), int(number_at(rest, 1)), rest(9:40), number_at(rest, 41), number_at(rest, 49), &
                                   .false.)
    end do
  end subroutine read_names

  ! The next change of the log takes effect, if it is there and follows the last one
  subroutine read_change(last_end, is_there, is_done)
    integer(int64), intent(inout) :: last_end
    logical, intent(out) :: is_there, is_done
    type(envelope) :: e
    integer :: i, at, length, kind, n
    integer(int64) :: goes_on
    is_done = .true.
    is_there = mod(log_at, region_size) + unit <= region_size
    if (is_there) call read_envelope(log_at, kind_change, e, change, is_there)
    if (is_there) is_there = e%size >= 64
    if (is_there) is_there = number_at(change, 1) == change_number + 1 .and. are_equal(last_check, change(17:48))
    if (.not. is_there) return
    call copy_part(e%header, 65, last_check, 1, 32)
    log_at = log_at + stored_size(e%size)
    change_number = change_number + 1
    at = 64
    goes_on = 0
    do i = 1, int(number_at(change, 57))
      is_done = at + 16 <= e%size
      if (.not. is_done) return
      kind = int(number_at(change, at + 1))
      length = int(number_at(change, at + 9))
      is_done = length >= 0 .and. at + 16 + length <= e%size
      if (.not. is_done) return
      at = at + 16
      select case (kind)
      case (item_value, item_list)
        call put_logged(kind, at, length, n)
        is_done = n > 0
      case (item_pack)
        call take_pack(at, last_end, is_done)
      case (item_name)
        call take_name(at, change_number, is_done)
      case (item_goes_on)
        goes_on = number_at(change, at + 1)
      case default
        is_done = .false.
      end select
      if (.not. is_done) return
      at = at + (length + 7)/8*8
    end do
    if (goes_on > 0) log_at = goes_on
  end subroutine read_change

  subroutine put_logged(kind, at, length, n)         ! a value that stands in the change
    integer, intent(in) :: kind, at, length
    integer, intent(out) :: n
    n = 0
    if (kind == item_value) call put_value(change(at + 1:at + length), n)
    if (kind == item_list .and. length > 32) call put_record(kind_pieces, change(at + 33:at + length), change(at + 1:at + 32), n)
  end subroutine put_logged

  subroutine take_pack(at, last_end, is_done)
    integer, intent(in) :: at
    integer(int64), intent(out) :: last_end
    logical, intent(out) :: is_done
    type(envelope) :: e
    integer(int64) :: address
    integer :: n
    address = number_at(change, at + 33)
    last_end = address
    call read_header(address, kind_pack, e, is_done)
    if (.not. is_done) return
    last_end = address + stored_size(e%size)
    call add_pack(address, e%size, change(at + 1:at + 32), n)
    is_done = n > 0
    if (is_done) call add_pack_values(n, is_done)
  end subroutine take_pack

  subroutine take_name(at, count, is_done)
    integer, intent(in) :: at
    integer(int64), intent(in) :: count
    logical, intent(out) :: is_done
    integer(int64) :: head
    integer :: length, kind
    character(len=1) :: hash(32)
    head = number_at(change, at + 1)
    length = int(iand(head, 65535_int64))
    kind = 0
    is_done = length >= 1 .and. length <= name_length
    if (.not. is_done) return
    call clear_part(hash, 1, 32)
    if (ishft(head, -32) == inline) then
      kind = int(number_at(change, at + 17 + length))
      call copy_part(change, at + 25 + length, hash, 1, 32)
    end if
    call enter_name(change(at + 17:at + 16 + length), kind, hash, count, number_at(change, 9), .false.)
  end subroutine take_name

  ! A confirmed change behind the end of the log means that one between them was lost. Then nothing is written any more.
  ! The search may end after the largest size of a change, as each one is confirmed before the next begins
  subroutine look_for_later()
    type(envelope) :: e
    integer(int64) :: at
    logical :: is_there
    at = log_at
    do while (at < log_at + 2*change_room .and. mod(at, region_size) + unit <= region_size)
      call read_envelope(at, kind_change, e, change, is_there)
      if (is_there) is_there = e%size >= 64
      if (is_there) is_there = number_at(change, 1) > change_number .and. number_at(change, 49) == 1
      if (is_there) trouble = trouble_damage
      if (is_there) return
      at = at + unit
      if (at == region_size*region_count) return
    end do
  end subroutine look_for_later
end module store
