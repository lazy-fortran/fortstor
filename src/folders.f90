! Folders: a map from names to entries with mode, time, length and content, see "Folders" in FORMAT.md. A path begins below the main
! folder, its parts are separated by /. A change makes new maps for the changed folder and those above it, all others stay.
module folders
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part
  use maps, only: start_map, add_to_map, end_map, open_map, next_in_map, removed, inline, hashed, key_limit, rest_limit
  implicit none
  private
  public :: entry, small_limit, is_folder, is_file, is_link, format_bits
  public :: read_entry, add_entry, find_entry, change_entry, is_valid_path

  integer, parameter :: is_folder = 16384, is_file = 32768, is_link = 40960, format_bits = 61440      ! as in inode(7)
  integer, parameter :: small_limit = 72             ! so many bytes of content stand in the entry itself
  integer, parameter :: level_limit = 100

  type :: entry
    logical :: is_there
    logical :: is_small                ! the content stands here, otherwise the value with this hash has it
    integer :: mode                    ! kind and rights
    integer(int64) :: time             ! nanoseconds since 1970
    integer(int64) :: length           ! a device has its number here
    character(len=1) :: hash(32)
    character(len=1) :: small(small_limit)
  end type entry

  type(entry) :: level(level_limit)    ! the folders on the way to an entry. The first one is the main folder

contains

  subroutine read_entry(kind, rest, rest_length, e)  ! what next_in_map gives. Not there: it is damaged
    integer, intent(in) :: kind, rest_length
    character(len=1), intent(in) :: rest(:)
    type(entry), intent(inout) :: e
    e%is_there = (kind == inline .and. rest_length >= 24 .and. rest_length <= 24 + small_limit) .or. &
      (kind == hashed .and. rest_length == 56)
    if (.not. e%is_there) return
    e%is_small = kind == inline
    e%mode = int(iand(number_at(rest, 1), 65535_int64))
    e%time = number_at(rest, 9)
    e%length = number_at(rest, 17)
    if (kind == hashed) call copy_part(rest, 25, e%hash, 1, 32)
    if (kind == inline) call copy_part(rest, 25, e%small, 1, rest_length - 24)
    if (iand(e%mode, format_bits) /= is_file .and. iand(e%mode, format_bits) /= is_link) return
    if (kind == inline) e%is_there = e%length == rest_length - 24
    if (e%length < 0) e%is_there = .false.
  end subroutine read_entry

  subroutine add_entry(name, e)        ! to the map that is being made
    character(len=1), intent(in) :: name(:)
    type(entry), intent(in) :: e
    character(len=1) :: rest(rest_limit)
    integer :: count
    call put_number(rest, 1, int(e%mode, int64))
    call put_number(rest, 9, e%time)
    call put_number(rest, 17, e%length)
    if (.not. e%is_small) then
      call copy_part(e%hash, 1, rest, 25, 32)
      call add_to_map(name, hashed, rest(1:56))
      return
    end if
    count = 0
    if (iand(e%mode, format_bits) == is_file .or. iand(e%mode, format_bits) == is_link) count = int(e%length)
    call copy_part(e%small, 1, rest, 25, count)
    call add_to_map(name, inline, rest(1:24 + count))
  end subroutine add_entry

  function is_valid_path(path) result(r)             ! no empty part, no . and no ..
    character(len=1), intent(in) :: path(:)
    logical :: r
    integer :: at, last
    r = size(path) == 0
    at = 1
    do while (at <= size(path))
      last = end_of_part(path, at)
      r = last >= at .and. last - at < key_limit .and. last /= size(path) - 1
      if (r .and. path(at) == '.') r = last > at + 1 .or. last == at + 1 .and. path(last) /= '.'
      if (.not. r) return
      at = last + 2
    end do
  end function is_valid_path

  function end_of_part(path, first) result(last)     ! of the part that begins at first
    character(len=1), intent(in) :: path(:)
    integer, intent(in) :: first
    integer :: last
    last = first - 1
    do while (last < size(path))
      if (path(last + 1) == '/') return
      last = last + 1
    end do
  end function end_of_part

  function order_of(a, a_length, b) result(r)        ! of names by their bytes. -1: a comes first, 0: they are equal
    character(len=1), intent(in) :: a(:), b(:)
    integer, intent(in) :: a_length
    integer :: r, i
    do i = 1, min(a_length, size(b))
      if (a(i) == b(i)) cycle
      r = 1
      if (ichar(a(i)) < ichar(b(i))) r = -1
      return
    end do
    r = 0
    if (a_length < size(b)) r = -1
    if (a_length > size(b)) r = 1
  end function order_of

  subroutine find_in_folder(folder, name, e, is_done)
    character(len=1), intent(in) :: folder(:), name(:)           ! hash of the folder
    type(entry), intent(inout) :: e
    logical, intent(out) :: is_done    ! it could be read
    character(len=1) :: key(key_limit), rest(rest_limit)
    integer :: length, kind, rest_length, order
    e%is_there = .false.
    call open_map(folder, is_done)
    do while (is_done)
      call next_in_map(key, length, kind, rest, rest_length, is_done)
      if (.not. is_done .or. kind == -1) return
      order = order_of(key, length, name)
      if (order > 0) return
      if (order < 0 .or. kind == removed) cycle
      call read_entry(kind, rest, rest_length, e)
      is_done = e%is_there
      return
    end do
  end subroutine find_in_folder

  ! The entry at a path. The empty path is the main folder. Nothing is there if a part before the last one is no folder
  subroutine find_entry(root, path, e, is_done)
    character(len=1), intent(in) :: root(:), path(:)
    type(entry), intent(inout) :: e
    logical, intent(out) :: is_done
    integer :: count, first
    call find_level(root, path, count, first, is_done)
    e%is_there = .false.
    if (.not. is_done .or. count == 0) return
    if (first > size(path)) e = level(1)
    if (first <= size(path)) call find_in_folder(level(count)%hash, path(first:size(path)), e, is_done)
  end subroutine find_entry

  subroutine find_level(root, path, count, first, is_done)       ! the folders above the last part, which begins at first
    character(len=1), intent(in) :: root(:), path(:)
    integer, intent(out) :: count, first             ! count 0: one of them does not exist
    logical, intent(out) :: is_done
    integer :: last
    level(1)%is_there = .true.
    level(1)%is_small = .false.
    level(1)%mode = is_folder + 493
    level(1)%time = 0
    level(1)%length = 0
    call copy_part(root, 1, level(1)%hash, 1, 32)
    first = 1
    count = 1
    is_done = is_valid_path(path)
    if (.not. is_done) count = 0
    is_done = .true.
    do while (count > 0 .and. first <= size(path))
      last = end_of_part(path, first)
      if (last == size(path)) return
      is_done = count < level_limit
      if (is_done) call find_in_folder(level(count)%hash, path(first:last), level(count + 1), is_done)
      if (.not. is_done) return
      count = count + 1
      first = last + 2
      if (.not. level(count)%is_there) count = 0
      if (count == 0) return
      if (iand(level(count)%mode, format_bits) /= is_folder .or. level(count)%is_small) count = 0
    end do
  end subroutine find_level

  ! The hash of the main folder after the entry at this path was exchanged, added, or removed, if e is not there. The value with the
  ! content is already in the store
  subroutine change_entry(root, path, e, time, new_root, is_done)
    character(len=1), intent(in) :: root(:), path(:)
    type(entry), intent(in) :: e
    integer(int64), intent(in) :: time
    character(len=1), intent(inout) :: new_root(:)
    logical, intent(out) :: is_done
    type(entry) :: new
    character(len=1) :: hash(32)
    integer :: count, first, behind
    call find_level(root, path, count, first, is_done)
    is_done = is_done .and. count > 0 .and. first <= size(path)
    behind = size(path)
    new = e
    do while (is_done .and. count > 0)
      call exchange(level(count)%hash, path(first:behind), new, hash, is_done)
      if (.not. is_done) return
      new = level(count)
      if (behind == size(path)) new%time = time
      call copy_part(hash, 1, new%hash, 1, 32)
      count = count - 1
      behind = first - 2
      first = behind
      do while (first > 1)
        if (path(first - 1) == '/') exit
        first = first - 1
      end do
    end do
    if (is_done) call copy_part(hash, 1, new_root, 1, 32)
  end subroutine change_entry

  subroutine exchange(folder, name, new, hash, is_done)          ! a copy of the folder with another entry
    character(len=1), intent(in) :: folder(:), name(:)
    type(entry), intent(in) :: new
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    character(len=1) :: key(key_limit), rest(rest_limit)
    integer :: length, kind, rest_length, order
    logical :: is_waiting
    is_waiting = new%is_there
    call open_map(folder, is_done)
    if (.not. is_done) return
    call start_map()
    do
      call next_in_map(key, length, kind, rest, rest_length, is_done)
      if (.not. is_done) return
      if (kind == -1) exit
      order = order_of(key, length, name)
      if (order >= 0 .and. is_waiting) then
        call add_entry(name, new)
        is_waiting = .false.
      end if
      if (order /= 0 .and. kind /= removed) call add_to_map(key(1:length), kind, rest(1:rest_length))
    end do
    if (is_waiting) call add_entry(name, new)
    call end_map(hash, is_done)
  end subroutine exchange
end module folders
