! Removal of values that nothing leads to any more. What is alive in regions that hold little of it moves to new packs. Two start
! records later the old regions are free. A power cut in between loses nothing, as the old packs stay until then.
module cleaning
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at
  use regions, only: region_size, region_count, region_of, writing_region, free_regions, rest_of_region
  use packs, only: p, pack_count, drop_pack
  use values, only: v, value_count, value_limit, find_value, value_hash, keep_value, move_value, drop_value, write_pack, trouble, &
                    trouble_damage
  use maps, only: open_map, next_in_map, hashed, key_limit, rest_limit
  use store, only: name_count, name_at, sum_up, renew, close_gaps, go_on_after_recovery, names_value, names_map, names_folder
  implicit none
  private
  public :: start_cleaning, clean, new_number, clean_with, restart

  integer, parameter :: format_bits = 61440, folder_bits = 16384           ! of the mode of a file: S_IFMT and S_IFDIR of inode(7)
  integer, parameter :: kept_regions = 1             ! stays free while values move, for index files
  integer(int64), parameter :: most_moved = 1073741824_int64               ! bytes in one cleaning, so that nobody waits for minutes
  integer, allocatable :: folder(:)                  ! values that are folders and have to be read. After cleaning new numbers
  logical, allocatable :: is_listed(:)               ! in folder. A folder may be alive without anybody having read it
  integer :: folders, read_folders
  integer(int64), allocatable :: alive(:)            ! bytes in each region
  logical, allocatable :: has_pack(:), is_going(:)

contains

  subroutine start_cleaning()          ! then keep_value for everything that is in use without a name, then clean
    integer :: i
    do i = 1, value_count
      v(i)%is_alive = .false.
    end do
  end subroutine start_cleaning

  subroutine clean(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    logical :: is_changed
    integer(int64) :: left
    call sum_up(time, is_done)
    call take_memory()
    if (is_done) call mark_names(is_done)
    is_changed = .true.
    left = most_moved
    do while (is_done .and. is_changed)
      call choose_regions(left, is_changed)
      if (.not. is_changed) exit
      call empty_regions(is_done)
      if (.not. is_done) exit
      call mark_names(is_done)         ! again. If something is missing now, the disk keeps the state before
      if (.not. is_done) trouble = trouble_damage
      if (is_done) call renew(time, is_done)
    end do
    if (is_done) call close_gaps(folder)
  end subroutine clean

  subroutine clean_with(numbers, count, time, is_done)           ! keeps also these values. Afterwards their new numbers stand there
    integer, intent(inout) :: numbers(:)
    integer, intent(in) :: count
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    logical :: is_kept
    integer :: i
    call start_cleaning()
    do i = 1, count
      call keep_value(numbers(i), is_kept)
    end do
    call clean(time, is_done)
    if (.not. is_done) return
    do i = 1, count
      numbers(i) = new_number(numbers(i))
    end do
  end subroutine clean_with

  subroutine take_memory()
    if (allocated(folder)) return
    allocate (folder(value_limit), is_listed(value_limit), alive(region_count), has_pack(region_count), is_going(region_count))
  end subroutine take_memory

  ! After recover_store the store takes changes again. The search has found old packs too. If all that the names lead to is there,
  ! packs without any of it go. If something is missing, all stay
  subroutine restart(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    logical :: is_whole
    integer :: i
    call take_memory()
    call start_cleaning()
    call mark_names(is_whole)
    if (is_whole) then
      do i = 1, pack_count
        folder(i) = 0                  ! here: values alive in this pack
      end do
      do i = 1, value_count
        if (v(i)%pack > 0 .and. v(i)%is_alive) folder(v(i)%pack) = folder(v(i)%pack) + 1
      end do
      do i = 1, value_count
        if (v(i)%pack <= 0) cycle
        if (folder(v(i)%pack) == 0) call drop_value(i)
      end do
      do i = 1, pack_count
        if (p(i)%address > 0 .and. folder(i) == 0) call drop_pack(i)
      end do
    end if
    call go_on_after_recovery(time, is_done)
    if (is_done) call close_gaps(folder)
  end subroutine restart

  function new_number(n) result(r)     ! of a value that was kept, right after cleaning. Numbers of dropped ones are used again
    integer, intent(in) :: n
    integer :: r
    r = folder(n)
  end function new_number

  subroutine mark_names(is_done)
    logical, intent(out) :: is_done
    character(len=1) :: text(100), hash(32)
    integer :: i, n, length, kind
    integer(int64) :: time
    is_done = .true.
    do i = 1, value_count
      is_listed(i) = .false.
    end do
    folders = 0
    read_folders = 0
    do i = 1, name_count
      call name_at(i, text, length, kind, hash, time)
      if (kind == 0) cycle
      n = find_value(hash)
      is_done = n > 0
      if (is_done .and. kind == names_value) call keep_value(n, is_done)
      if (is_done .and. kind == names_map) call mark_map(hash, .false., is_done)
      if (is_done .and. kind == names_folder) call add_folder(hash)
      do while (is_done .and. read_folders < folders)
        read_folders = read_folders + 1
        call mark_folder(folder(read_folders), is_done)
      end do
      if (.not. is_done) return
    end do
  end subroutine mark_names

  subroutine add_folder(hash)          ! once, also if several places lead to it
    character(len=1), intent(in) :: hash(:)
    integer :: n
    n = find_value(hash)
    if (n == 0) return
    if (is_listed(n)) return
    is_listed(n) = .true.
    folders = folders + 1
    folder(folders) = n
  end subroutine add_folder

  subroutine mark_folder(n, is_done)
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    call value_hash(n, hash)
    call mark_map(hash, .true., is_done)
  end subroutine mark_folder

  subroutine mark_map(root, is_folder, is_done)      ! reading a map marks its nodes, see maps.f90
    character(len=1), intent(in) :: root(:)
    logical, intent(in) :: is_folder
    logical, intent(out) :: is_done
    character(len=1) :: key(key_limit), rest(rest_limit)
    integer :: length, kind, rest_length, n, at
    integer(int64) :: mode
    call open_map(root, is_done)
    do while (is_done)
      call next_in_map(key, length, kind, rest, rest_length, is_done)
      if (.not. is_done .or. kind == -1) return
      if (kind /= hashed) cycle
      at = 1
      mode = 0
      if (is_folder) at = 25                         ! behind mode, time and size
      if (is_folder) mode = number_at(rest, 1)
      n = find_value(rest(at:at + 31))
      is_done = n > 0
      if (.not. is_done) return
      if (iand(mode, int(format_bits, int64)) == folder_bits) then
        call add_folder(rest(at:at + 31))
      else
        call keep_value(n, is_done)
      end if
    end do
  end subroutine mark_map

  ! Those with the least alive, as many as surely fit into half of the free regions
  subroutine choose_regions(left, is_any)
    integer(int64), intent(inout) :: left            ! so much may still move
    logical, intent(out) :: is_any
    integer :: i, r, best
    integer(int64) :: room
    do r = 1, region_count
      alive(r) = 0
      has_pack(r) = .false.
      is_going(r) = .false.
    end do
    do i = 1, pack_count
      if (p(i)%address > 0) has_pack(region_of(p(i)%address) + 1) = .true.
    end do
    do i = 1, value_count
      if (v(i)%pack <= 0 .or. .not. v(i)%is_alive) cycle
      r = region_of(p(v(i)%pack)%address) + 1
      alive(r) = alive(r) + v(i)%size
    end do
    is_any = .false.
    room = (free_regions - kept_regions)*region_size/2
    ! A full disk with little alive in every region would stay full otherwise, as after a recovery. Index files need room too
    if (free_regions <= kept_regions) room = (free_regions*region_size + rest_of_region())/4
    room = min(left, room)
    do
      best = 0
      do r = 1, region_count
        if (.not. has_pack(r) .or. is_going(r) .or. r == writing_region()) cycle
        if (alive(r) > region_size/4*3 .or. alive(r) > room) cycle
        if (best > 0) then
          if (alive(r) >= alive(best)) cycle
        end if
        best = r
      end do
      if (best == 0) return
      is_going(best) = .true.
      is_any = .true.
      room = room - alive(best)
      left = left - alive(best)
    end do
  end subroutine choose_regions

  subroutine empty_regions(is_done)
    logical, intent(out) :: is_done
    integer :: i
    is_done = .true.
    do i = 1, value_count
      if (v(i)%pack <= 0) cycle
      if (.not. is_going(region_of(p(v(i)%pack)%address) + 1)) cycle
      if (v(i)%is_alive) call move_value(i, is_done)
      if (.not. v(i)%is_alive) call drop_value(i)
      if (.not. is_done) return
    end do
    call write_pack()
    is_done = trouble == 0
    if (.not. is_done) return
    do i = 1, pack_count
      if (p(i)%address <= 0) cycle
      if (is_going(region_of(p(i)%address) + 1)) call drop_pack(i)
    end do
  end subroutine empty_regions
end module cleaning
