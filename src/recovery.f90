! Opens a store whose start records, index files or log are damaged. Every place of the disk is looked at. Packs tell their values
! themselves, and of each name the latest change counts. Writes nothing. After restart of cleaning.f90 the store goes on.
module recovery
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: read_disk
  use byte_numbers, only: number_at, copy_part, clear_part
  use envelopes, only: envelope, version_digit, stored_size, unit, kind_pack, kind_change, kind_start
  use regions, only: region_size, region_count, take_all_regions, clear_marks, mark_region
  use blocks, only: set_domain_key, read_header, read_envelope
  use writing, only: hash_envelope, change_number
  use packs, only: p, pack_count, add_pack, drop_pack
  use values, only: value_place, find_value, enter_place, open_pack_table, read_pack_entry, pack_entry, may_write, &
                    bytes_waiting, waiting_count, waiting, pack_room
  use names, only: name_count, count_of
  use key_pages, only: open_keys
  use store, only: take_memory, change, page, item_value, item_node, item_list, item_name, put_logged, take_name, read_names, &
                   start_again, renew
  implicit none
  private
  public :: recover_store, go_on_after_recovery

  integer, parameter :: recent = 65536
  integer(int64) :: recent_number(recent), recent_address(recent)          ! of the changes that were found
  integer(int64) :: best_start = 0     ! number of the newest start record that was found, and its map of names
  character(len=1) :: best_root(32)
  integer, parameter :: part_size = 1048576
  character(len=1), allocatable :: part(:)
  integer(int64), allocatable :: written(:)          ! number of the last change before each pack

contains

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
    may_write = .false.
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
    allocate (written(pack_count))
    do i = 1, pack_count
      call add_found_values(i)
    end do
    deallocate (written)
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
      if (part(i + 1) == 'f' .and. part(i + 7) == version_digit) kind = int(iand(number_at(part, i + 9), 7_int64))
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
    integer :: n, count, at_entry
    integer(int64) :: before
    logical :: is_there
    call read_header(at, kind_pack, e, is_there)
    if (is_there) call hash_envelope(at, e%size, hash, is_there)
    n = 0
    if (is_there) call add_pack(at, e%size, 0_int64, hash, n)
    if (n == 0) return
    call open_pack_table(n, count, at_entry, before, is_there)
    if (is_there) length = stored_size(e%size)
    if (.not. is_there) call drop_pack(n)            ! a power cut left only its beginning
  end subroutine take_found_pack

  subroutine add_found_values(n)       ! of several copies the latest counts, as cleaning moved it
    integer, intent(in) :: n
    character(len=1) :: hash(32)
    type(value_place) :: place, known
    integer :: i, count, at
    logical :: is_there, is_later
    call open_pack_table(n, count, at, written(n), is_there)
    do i = 1, count
      if (is_there) call read_pack_entry(n, at + (i - 1)*pack_entry, hash, place, is_there)
      if (.not. is_there) return
      call find_value(hash, known, is_later)
      if (known%kind /= 0) is_later = written(n) >= written(known%pack)
      if (is_later) call enter_place(hash, place)
    end do
  end subroutine add_found_values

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
    if (is_there) is_there = e%size >= 72
    if (.not. is_there) return
    length = stored_size(e%size)
    if (number_at(page, 1) <= best_start) return
    best_start = number_at(page, 1)
    call copy_part(page, 41, best_root, 1, 32)
  end subroutine take_found_start

  subroutine take_old_change(address)
    integer(int64), intent(in) :: address
    type(envelope) :: e
    integer :: i, at, length, kind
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
      if (kind == item_value .or. kind == item_node .or. kind == item_list) then
        if (bytes_waiting + length + 8 <= pack_room .and. waiting_count < size(waiting)) call put_logged(kind, at, length, is_there)
      end if
      if (kind == item_name) then
        is_there = count_of(change(at + 17:at + 16 + int(iand(number_at(change, at + 1), 65535_int64)))) >= number_at(change, 1)
        if (.not. is_there) call take_name(at, number_at(change, 1), is_there)
      end if
      at = at + (length + 7)/8*8
    end do
  end subroutine take_old_change

  subroutine go_on_after_recovery(time, is_done)     ! writes the index, start records and a new log. No pack is touched
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    integer :: i
    call clear_marks()
    do i = 1, pack_count
      if (p(i)%address > 0) call mark_region(p(i)%address)
    end do
    call start_again()
    call renew(time, is_done)
  end subroutine go_on_after_recovery
end module recovery
