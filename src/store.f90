! A store on a bare disk: names for values and maps that change together or not at all, and are there again after a power cut.
! A change goes to the log and is confirmed when the disk has it. From time to time a start record sums up all changes before it.
! See FORMAT.md.
module store
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk, write_disk, flush_disk, random_bytes, disk_bytes, read_ahead, keep_near, forget_near
  use byte_numbers, only: number_at, put_number, copy_part, clear_part, are_equal
  use envelopes, only: envelope, stored_size, unit, largest_content, kind_change, kind_start, kind_list, kind_packs
  use regions, only: region_size, region_count, open_regions, take_all_regions, clear_marks, mark_region, take_region, &
                     free_unused, take_place, continue_behind, next_place, for_packs, for_index, for_nodes
  use blocks, only: open_blocks, set_domain_key, read_envelope, keep_part, is_readable
  use writing, only: trouble, trouble_disk, trouble_full, trouble_damage, open_writing, write_envelope, wait_for_disk, &
                     change_number
  use packs, only: p, pack_count, open_packs, add_pack, pack_sizes, page_limit, page_count, page_address, page_bytes, page_entry, &
                   largest_page, goal_of, write_pages, read_page, put_pages
  use sorted_runs, only: index_places, saved_size, save_index_table, load_index_table, file_size, head_place, most_entries
  use merges, only: flush_entries, check_new_files, forget_new_files
  use values, only: open_values, forget_values, put_value, put_node, put_record, kind_pieces, write_pack, &
                    add_pack_values, read_tables_ahead, tables_limit, waiting, waiting_count, logged_waiting, content, &
                    largest_pack, values_index, is_large, may_write, is_replay, logged_limit, new_packs, new_pack
  use marks, only: marks_index, is_marking, end_marks
  use nodes, only: open_nodes
  use maps, only: map_writer, start_map, add_to_map, end_map, map_reader, open_map, next_in_map, inline, entry_size, put_map_entry
  use names, only: name, name_count, name_length, enter_name, forget_removed
  use key_pages, only: write_keys, clear_keys, open_keys, by_password, without_key
  implicit none
  private
  public :: make_store, find_version, open_store, commit, sum_up, renew, take_memory
  ! For recovery.f90
  public :: change, page, item_value, item_node, item_list, item_name, put_logged, take_name, read_names, start_again

  integer, parameter :: item_value = 1, item_pack = 2, item_name = 4, item_goes_on = 5, item_list = 6, &
                        item_node = 7
  integer, parameter :: change_room = 1048576, inline_room = 524288                  ! more goes into packs
  integer, parameter :: start_size = 160
  integer(int64), parameter :: log_part = 33554432_int64         ! a start record follows when the log has so many bytes

  character(len=1) :: last_check(32)   ! key check of the last change
  integer(int64) :: log_at = 0         ! address of the next change
  integer, parameter :: logged_packs_limit = 64      ! the next opening reads the tables of all packs that the log names
  integer :: logged_packs = 0
  character(len=1), allocatable :: change(:)
  integer :: change_length, items

  integer(int64) :: start_number = 0   ! of the present start record
  integer :: start_place = 0           ! of the newer start record, 0 or 1
  integer(int64) :: start_log(2) = [0, 0]            ! region of the log for the start record at each place
  integer :: named_limit = 0, named_count(2) = [0, 0]            ! envelopes that each of them needs besides packs
  integer(int64), allocatable :: named(:), page_places(:), page_lengths(:)
  character(len=1), allocatable :: list(:)           ! of the index files and the pages with packs
  character(len=1) :: page(unit)

  integer :: late_pack(tables_limit), late = 0  ! packs of the log whose tables are still to be read. Many at a time are quicker

  type(map_writer) :: names_writer
  type(map_reader) :: names_reader

contains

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
    call put_number(change, 57, int(items, int64))
    call write_envelope(for_packs, kind_change, change(1:change_length), log_at, hash, last_check)
    call wait_for_disk()
    if (trouble /= 0) return
    call keep_near(log_at, int(stored_size(change_length), int64))
    log_at = log_at + stored_size(change_length)
    change_number = change_number + 1
  end subroutine write_change

  ! All new names, with the values they need. Afterwards a power cut does not touch them. is_done is false if there is trouble
  subroutine commit(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: i, n, sum
    n = 0
    do i = 1, name_count
      if (name(i)%is_new) n = n + 1
    end do
    is_done = trouble == 0
    if (n == 0 .or. .not. is_done) return
    sum = 0
    do i = logged_waiting + 1, waiting_count
      sum = sum + 56 + waiting(i)%size
      if (sum > inline_room) exit
    end do
    if (sum > inline_room) call write_pack()
    do i = 1, name_count
      if (.not. name(i)%is_new) cycle
      name(i)%count = change_number + 1
      name(i)%time = time
    end do
    if (is_large) then                 ! a start record tells it instead of the log
      change_number = change_number + 1
    else
      call log_change(time)
    end if
    is_done = trouble == 0
    if (.not. is_done) return
    do i = 1, name_count
      name(i)%is_new = .false.
    end do
    if (is_large .or. mod(log_at, region_size) > log_part .or. values_index%count > logged_limit &
        .or. logged_packs >= logged_packs_limit) then
      call write_starts(time, .false., is_done)
    end if
  end subroutine commit

  subroutine log_change(time)
    integer(int64), intent(in) :: time
    integer :: i, n, at, kind
    character(len=1) :: rest(40)
    if (new_packs > 0) call wait_for_disk()          ! what a change relies on is there before it
    if (trouble /= 0) return
    call start_change(time)
    do i = 1, new_packs
      n = new_pack(i)
      call copy_part(p(n)%hash, 1, change, change_length + 17, 32)
      call put_number(change, change_length + 49, p(n)%address)
      call put_number(change, change_length + 57, pack_sizes(n))
      call add_item(item_pack, 48)
    end do
    do i = logged_waiting + 1, waiting_count
      at = change_length + 16
      if (waiting(i)%kind == kind_pieces) then       ! the hash of a list is not that of its bytes
        call copy_part(waiting(i)%hash, 1, change, at + 1, 32)
        call copy_part(content, waiting(i)%position + 1, change, at + 33, waiting(i)%size)
        call add_item(item_list, 32 + waiting(i)%size)
      else
        call copy_part(content, waiting(i)%position + 1, change, at + 1, waiting(i)%size)
        kind = item_value
        if (waiting(i)%is_node) kind = item_node
        call add_item(kind, waiting(i)%size)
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
    end do
    call write_change()
    logged_waiting = waiting_count
    logged_packs = logged_packs + new_packs
    new_packs = 0
  end subroutine log_change

  subroutine sum_up(time, is_done)     ! commits and writes a start record, so that the next opening is quick
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    call commit(time, is_done)
    if (is_done) call write_starts(time, .false., is_done)
  end subroutine sum_up

  ! ------ Start records

  subroutine renew(time, is_done)      ! after values have moved
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    call write_starts(time, .true., is_done)
  end subroutine renew

  ! The start record at both places, one after the other, so that one of them is always whole. Both say the same afterwards
  subroutine write_starts(time, is_checked, is_done)
    integer(int64), intent(in) :: time
    logical, intent(in) :: is_checked
    logical, intent(out) :: is_done
    start_number = start_number + 1
    call write_start(time, is_done)
    if (is_done .and. is_checked) call check_start(is_done)
    if (is_done) call write_start(time, is_done)
    if (.not. is_done) return
    call free_unused()                 ! now neither of the two records leads there
    new_packs = 0
    logged_packs = 0
    is_large = .false.
    call forget_new_files(values_index)
  end subroutine write_starts

  ! Reads what was written, before the other record goes, which still leads to the state before. If something is wrong, this
  ! one goes instead
  subroutine check_start(is_done)
    logical, intent(out) :: is_done
    type(envelope) :: e
    integer :: i
    call read_envelope(start_place*region_size, kind_start, e, page, is_done)
    if (is_done) is_done = number_at(page, 1) == change_number
    if (is_done) call read_envelope(number_at(page, 97), kind_list, e, list, is_done)
    do i = 1, page_count()
      if (is_done) call read_envelope(page_address(i), kind_packs, e, content, is_done)
    end do
    if (is_done) call check_new_files(values_index, is_done)
    if (is_done) return
    call clear_part(page, 1, unit)
    call write_disk(start_place*region_size, page, is_done)
    if (is_done) call flush_disk(is_done)
    is_done = .false.
    if (trouble == 0) trouble = trouble_damage
  end subroutine check_start

  subroutine write_start(time, is_done)              ! all names are committed
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: new, length
    integer(int64) :: place, list_address
    character(len=1) :: root(32), hash(32), check(32), list_hash(32)
    call forget_removed()
    call write_names(root, is_done)
    call write_pack()                                ! none waits any more, so content is free in check_start
    if (trouble == 0) call flush_entries(values_index, is_done)
    if (trouble == 0 .and. .not. is_done) trouble = trouble_damage
    if (trouble == 0) call write_pages()
    new = 2 - start_place                            ! the other place
    list_address = -1
    length = 0
    if (trouble == 0) call make_list(length)
    call write_envelope(for_index, kind_list, list(1:length), list_address, list_hash, check)
    if (trouble == 0 .and. mod(log_at, region_size) > log_part) call move_log(time)
    place = -1                         ! a copy, which only recovery looks for
    if (trouble == 0) call take_place(for_index, stored_size(start_size), place)
    if (trouble == 0 .and. place == -1) trouble = trouble_full
    call wait_for_disk()
    is_done = trouble == 0
    if (.not. is_done) return
    call clear_part(page, 1, unit)
    call put_number(page, 1, change_number)
    call copy_part(last_check, 1, page, 9, 32)
    call copy_part(root, 1, page, 41, 32)
    call put_number(page, 73, log_at)
    call put_number(page, 81, next_place(for_packs))
    call put_number(page, 89, next_place(for_index))
    call put_number(page, 97, list_address)
    call put_number(page, 105, int(length, int64))
    call copy_part(list_hash, 1, page, 113, 32)
    call put_number(page, 145, start_number)
    call put_number(page, 153, next_place(for_nodes))
    call write_envelope(for_index, kind_start, page(1:start_size), place, hash, check)
    place = (new - 1)*region_size
    call write_envelope(for_index, kind_start, page(1:start_size), place, hash, check)
    call wait_for_disk()
    is_done = trouble == 0
    if (.not. is_done) return
    start_place = new - 1
    start_log(new) = log_at
    call note_named(new, list_address)
    call keep_named(list_address, length)
    call mark_all()
  end subroutine write_start

  subroutine write_names(root, is_done)              ! as a map
    character(len=1), intent(inout) :: root(:)
    logical, intent(out) :: is_done
    character(len=1) :: rest(56)
    integer :: i
    call start_map(names_writer)
    do i = 1, name_count
      call put_number(rest, 1, int(name(i)%kind, int64))
      call copy_part(name(i)%hash, 1, rest, 9, 32)
      call put_number(rest, 41, name(i)%count)
      call put_number(rest, 49, name(i)%time)
      call add_to_map(names_writer, name(i)%text(1:name(i)%length), inline, rest)
    end do
    call end_map(names_writer, root, is_done)
  end subroutine write_names

  subroutine make_list(length)         ! two parts, each behind the number of its bytes: index files, pages with packs
    integer, intent(out) :: length
    integer :: n
    n = saved_size(values_index)
    call put_number(list, 1, int(n, int64))
    call save_index_table(values_index, list(9:8 + n))
    length = 8 + n
    n = page_count()*page_entry
    call put_number(list, length + 1, int(n, int64))
    call put_pages(list, length + 8)
    length = length + 8 + n
  end subroutine make_list

  subroutine note_named(place, list_address)
    integer, intent(in) :: place
    integer(int64), intent(in) :: list_address
    integer :: i, count
    count = (place - 1)*named_limit + 1
    named(count) = list_address
    do i = 1, page_count()
      count = count + 1
      named(count) = page_address(i)
    end do
    call index_places(values_index, named, count)
    named_count(place) = count - (place - 1)*named_limit
  end subroutine note_named

  subroutine keep_named(list_address, length)        ! what the next start reads besides the log. It reads an index file by its head
    integer(int64), intent(in) :: list_address
    integer, intent(in) :: length
    integer :: i, j, n
    call forget_near()
    call keep_part(list_address, length, 0)
    do i = 1, page_count()
      call keep_near(page_address(i), int(page_bytes(i), int64))
    end do
    do i = 1, size(values_index%r)
      do j = values_index%r(i)%first, values_index%r(i)%first + values_index%r(i)%count - 1
        n = values_index%f(values_index%list(j))%entries
        call keep_part(values_index%f(values_index%list(j))%address, file_size(n), head_place(n))
      end do
    end do
  end subroutine keep_named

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
    integer :: i, j, place
    call clear_marks()
    do i = 1, pack_count
      if (p(i)%address > 0) call mark_region(p(i)%address)
    end do
    do place = 1, 2
      call mark_region(start_log(place))
      do i = 1, named_count(place)
        call mark_region(named((place - 1)*named_limit + i))
      end do
    end do
    call mark_region(log_at)
    if (.not. is_marking) return
    do i = 1, size(marks_index%r)
      do j = marks_index%r(i)%first, marks_index%r(i)%first + marks_index%r(i)%count - 1
        call mark_region(marks_index%f(marks_index%list(j))%address)
      end do
    end do
  end subroutine mark_all

  ! ------ Opening

  subroutine take_memory()
    integer :: list_room
    call open_regions()
    call open_blocks()
    call open_values()
    call open_nodes()
    call open_packs(int(min(16777216_int64, 20000 + disk_bytes()/1048576)))
    call end_marks()
    list_room = 16 + saved_size(values_index) + 72*values_index%file_limit + page_entry*page_limit
    call open_writing(max(max(largest_pack, list_room), file_size(most_entries(values_index))))
    if (allocated(change)) return
    named_limit = 1 + page_limit + values_index%file_limit
    allocate (change(change_room + 65536), named(2*named_limit), list(list_room))
    allocate (page_places(page_limit), page_lengths(page_limit))
  end subroutine take_memory

  ! What was on the disk is lost. kind: by_password or without_key, then everybody can read the store
  subroutine make_store(kind, password, length, recovery, time, is_done)
    integer, intent(in) :: kind
    character(len=1), intent(in) :: password(:), recovery(:)
    integer, intent(in) :: length
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    character(len=1) :: key(32)
    is_done = kind == without_key .or. kind == by_password .and. length > 0
    if (.not. is_done) return
    call take_memory()
    is_done = region_count >= 9
    if (.not. is_done) return
    call clear_part(page, 1, unit)
    call write_disk(0_int64, page, is_done)          ! no old start record may count
    if (is_done) call write_disk(region_size, page, is_done)
    if (is_done) call flush_disk(is_done)
    if (.not. is_done) return
    if (kind == without_key) then
      call clear_part(key, 1, 32)
      call clear_keys(is_done)
    else
      call random_bytes(key)
      call write_keys(password, length, recovery, key, is_done)
    end if
    call set_domain_key(key)
    if (.not. is_done) return
    name_count = 0
    change_number = 0
    call start_again()
    call write_starts(time, .false., is_done)
  end subroutine make_store

  subroutine start_again()             ! with a new log and no start record
    call clear_part(last_check, 1, 32)
    call take_region(log_at)
    if (log_at < 0) trouble = trouble_full
    start_log(1) = max(0_int64, log_at)
    start_log(2) = start_log(1)
    named_count(1) = 0
    named_count(2) = 0
    start_number = 0
    start_place = 1
    may_write = .true.
  end subroutine start_again

  ! Of the format of the store on the disk, 0: there is none. open_store refuses all but format_version of envelopes.f90
  subroutine find_version(version)
    integer, intent(out) :: version
    character(len=8), parameter :: mark = 'fstor ? '
    character(len=1) :: head(4096)
    integer :: place, i
    logical :: is_done
    do place = 1, 2
      version = 0
      call read_disk((place - 1)*region_size, head, is_done)
      if (is_done) version = ichar(head(7)) - 48
      do i = 1, 6
        if (head(i) /= mark(i:i)) version = 0
      end do
      if (version > 0) return
    end do
  end subroutine find_version

  subroutine open_store(kind, secret, length, is_right, is_done) ! kind: by_password, by_recovery, by_key or without_key
    integer, intent(in) :: kind, length
    character(len=1), intent(in) :: secret(:)
    logical, intent(out) :: is_right, is_done        ! is_done is false if something is damaged
    character(len=1) :: key(32), root(32)
    integer(int64) :: number(2)
    integer :: place
    logical :: is_there
    is_done = .false.
    call take_memory()
    call open_keys(kind, secret, length, key, is_right)
    if (.not. is_right) return
    call set_domain_key(key)
    call take_all_regions()
    may_write = .false.
    do place = 1, 2
      call read_start(place, number(place))
    end do
    is_done = max(number(1), number(2)) >= 0
    if (.not. is_done) return
    start_place = 0
    if (number(2) > number(1)) start_place = 1
    call read_start(start_place + 1, start_number)     ! the index is that of this record from now on
    change_number = number_at(page, 1)
    call copy_part(page, 9, last_check, 1, 32)
    call copy_part(page, 41, root, 1, 32)
    log_at = number_at(page, 73)
    call continue_behind(for_packs, number_at(page, 81))
    call continue_behind(for_index, number_at(page, 89))
    call continue_behind(for_nodes, number_at(page, 153))
    call read_pages(is_done)
    call keep_named(number_at(page, 97), int(number_at(page, 105)))
    name_count = 0
    if (is_done) call read_names(root, is_done)
    if (.not. is_done) return
    call fetch(log_at, region_size - mod(log_at, region_size))
    late = 0
    logged_packs = 0
    is_replay = .true.
    is_there = .true.
    do while (is_there .and. is_done)
      call read_change(is_there, is_done)
    end do
    if (is_done) call add_late_packs(is_done)
    is_replay = .false.
    call mark_all()
    if (is_done) call look_for_later()
    is_done = is_done .and. trouble == 0
    logged_waiting = waiting_count
    is_large = number(1) /= number(2)                ! one was lost, so the next change writes both
    may_write = .true.
  end subroutine open_store

  ! Into page and the index. number is -1 if it is not valid
  subroutine read_start(place, number)
    integer, intent(in) :: place
    integer(int64), intent(out) :: number
    type(envelope) :: e
    integer :: first, last, n
    logical :: is_valid
    number = -1
    named_count(place) = 0
    start_log(place) = 0
    call read_envelope((place - 1)*region_size, kind_start, e, page, is_valid)
    if (is_valid) is_valid = e%size == start_size
    if (is_valid) is_valid = number_at(page, 105) >= 16 .and. number_at(page, 105) <= size(list)
    if (.not. is_valid) return
    call fetch(number_at(page, 97), int(stored_size(int(number_at(page, 105))), int64))
    if (is_valid) call read_envelope(number_at(page, 97), kind_list, e, list, is_valid)
    if (is_valid) is_valid = e%size == number_at(page, 105) .and. e%size >= 16
    if (is_valid) is_valid = number_at(list, 1) >= 0 .and. number_at(list, 1) <= e%size - 16
    if (.not. is_valid) return
    n = int(number_at(list, 1))
    call load_index_table(values_index, list(9:8 + n), is_valid)
    first = 16 + n
    last = e%size
    if (is_valid) is_valid = number_at(list, 9 + n) == last - first .and. mod(last - first, page_entry) == 0 &
      .and. (last - first)/page_entry <= page_limit
    if (.not. is_valid) return
    n = (place - 1)*named_limit + 1
    named(n) = number_at(page, 97)
    do while (first < last)
      n = n + 1
      named(n) = number_at(list, first + 33)
      first = first + page_entry
    end do
    call index_places(values_index, named, n)
    named_count(place) = n - (place - 1)*named_limit
    number = number_at(page, 145)
    start_log(place) = number_at(page, 73)
  end subroutine read_start

  subroutine fetch(at, length)         ! in large parts
    integer(int64), intent(in) :: at, length
    integer(int64) :: places(1), lengths(1)
    places(1) = at
    lengths(1) = length
    call read_ahead(places, lengths)
  end subroutine fetch

  subroutine read_pages(is_done)       ! of the packs that list names
    logical, intent(out) :: is_done
    integer :: at, last, i
    at = 16 + int(number_at(list, 1))
    last = at + int(number_at(list, at - 7))
    do i = 1, (last - at)/page_entry
      page_places(i) = number_at(list, at + (i - 1)*page_entry + 33)
      page_lengths(i) = min(int(largest_page, int64), region_size - mod(page_places(i), region_size))
    end do
    call read_ahead(page_places(1:(last - at)/page_entry), page_lengths(1:(last - at)/page_entry))
    is_done = .true.
    do while (is_done .and. at < last)
      call read_page(list(at + 1:at + page_entry), is_done)
      at = at + page_entry
    end do
  end subroutine read_pages

  subroutine read_names(root, is_done)
    character(len=1), intent(in) :: root(:)
    logical, intent(out) :: is_done
    call open_map(names_reader, root, is_done)
    do while (is_done)
      call next_in_map(names_reader, is_done)
      if (.not. is_done .or. names_reader%kind == -1) return
      is_done = names_reader%kind == inline .and. names_reader%rest_length == 56 .and. names_reader%key_length <= name_length
      if (is_done) call enter_name(names_reader%key(1:names_reader%key_length), int(number_at(names_reader%rest, 1)), &
                                   names_reader%rest(9:40), number_at(names_reader%rest, 41), number_at(names_reader%rest, 49), &
                                   .false.)
    end do
  end subroutine read_names

  subroutine read_change(is_there, is_done)
    logical, intent(out) :: is_there, is_done
    type(envelope) :: e
    integer :: i, at, length, kind
    integer(int64) :: goes_on
    is_done = .true.
    is_there = mod(log_at, region_size) + unit <= region_size
    if (is_there) call read_envelope(log_at, kind_change, e, change, is_there)
    if (is_there) is_there = e%size >= 64
    if (is_there) is_there = number_at(change, 1) == change_number + 1 .and. are_equal(last_check, change(17:48))
    if (.not. is_there) return
    call copy_part(e%header, 65, last_check, 1, 32)
    call keep_near(log_at, int(stored_size(e%size), int64))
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
      case (item_value, item_node, item_list)
        call put_logged(kind, at, length, is_done)
      case (item_pack)
        call take_pack(at, is_done)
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
    if (goes_on <= 0) return
    log_at = goes_on
    call fetch(log_at, region_size)
  end subroutine read_change

  subroutine put_logged(kind, at, length, is_done)   ! a value that stands in the change
    integer, intent(in) :: kind, at, length
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    if (kind == item_value) call put_value(change(at + 1:at + length), hash)
    if (kind == item_node) call put_node(change(at + 1:at + length), hash)
    if (kind == item_list .and. length > 32) call put_record(kind_pieces, change(at + 33:at + length), change(at + 1:at + 32))
    is_done = trouble == 0
  end subroutine put_logged

  subroutine take_pack(at, is_done)
    integer, intent(in) :: at
    logical, intent(out) :: is_done
    integer(int64) :: address, length, records
    integer :: n
    address = number_at(change, at + 33)
    length = iand(number_at(change, at + 41), 4294967295_int64)
    records = ishft(number_at(change, at + 41), -32)
    is_done = length >= 8 .and. length <= largest_content .and. iand(records, 1073741823_int64) <= largest_content
    if (.not. is_done) return
    call add_pack(address, int(length), records, change(at + 1:at + 32), n)
    is_done = n > 0
    if (is_done) call continue_behind(goal_of(p(n)%holds_nodes), address + stored_size(int(length)))
    call forget_values()               ! as when it was written: all that waited stand in it
    if (.not. is_done) return
    late = late + 1
    logged_packs = logged_packs + 1
    late_pack(late) = n
    if (late == size(late_pack)) call add_late_packs(is_done)
  end subroutine take_pack

  subroutine add_late_packs(is_done)   ! nothing before has asked for their values, else the log would name them once more
    logical, intent(out) :: is_done
    integer :: i
    is_done = .true.
    call read_tables_ahead(late_pack(1:late))
    do i = 1, late
      if (is_done) call add_pack_values(late_pack(i), is_done)
    end do
    late = 0
  end subroutine add_late_packs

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

  subroutine look_for_later()
    type(envelope) :: e
    integer(int64) :: at
    logical :: is_there
    at = log_at
    do while (at < log_at + 2*change_room .and. mod(at, region_size) + unit <= region_size)
      call read_envelope(at, kind_change, e, change, is_there)
      if (.not. is_readable) trouble = trouble_disk  ! a bucket that does not answer is not the end of the log
      if (is_there) is_there = e%size >= 64
      if (is_there) is_there = number_at(change, 1) > change_number .and. number_at(change, 49) == 1
      if (is_there) trouble = trouble_damage
      if (is_there) return
      at = at + unit
      if (at == region_size*region_count) return
    end do
  end subroutine look_for_later
end module store
