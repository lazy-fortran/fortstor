! Removal of values that nothing leads to any more. What is alive in regions that hold little of it moves to new places. Two start
! records later the old regions are free. A power cut in between loses nothing, as the old packs stay until then.
module cleaning
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, copy_part
  use regions, only: region_size, region_count, region_of, is_being_written, free_regions, rest_of_region, for_packs
  use packs, only: p, pack_count, drop_pack
  use writing, only: trouble, trouble_damage
  use sorted_runs, only: file_size
  use merges, only: move_index_files
  use values, only: value_place, find_value, read_record, kind_pieces, move_value, enter_place, write_pack, open_pack_table, &
                    read_pack_entry, pack_entry, values_index
  use marks, only: start_marks, end_marks, mark, mark_of, is_alive, is_read
  use maps, only: map_reader, open_map, next_in_map, hashed
  use layers, only: read_layer_list, layer_limit, list_line
  use names, only: name_count, name_at, names_value, names_map, names_folder, names_layers
  use store, only: sum_up, renew
  use recovery, only: go_on_after_recovery
  implicit none
  private
  public :: begin_cleaning, keep_value, end_round, give_up_cleaning, restart

  integer, parameter :: format_bits = 61440, folder_bits = 16384           ! of the mode of a file: S_IFMT and S_IFDIR of inode(7)
  integer, parameter :: kept_regions = 3             ! stay free while values move, for index files
  integer(int64), parameter :: most_moved = 1073741824_int64               ! bytes in one cleaning, so that nobody waits for minutes
  integer, parameter :: folder_limit = 262144        ! folders that wait to be read
  character(len=1), allocatable :: folder(:)         ! their hashes
  integer :: folders
  integer(int64), allocatable :: alive(:)            ! bytes in each region
  logical, allocatable :: is_filled(:), is_going(:)
  type(map_reader) :: reader
  integer(int64) :: time_of_cleaning, left           ! so much may still move
  logical :: has_moved                               ! something in this cleaning

contains

  ! A cleaning goes in rounds. The host has values in use without a name, perhaps too many hashes for its memory: after begin_cleaning
  ! it tells them in every round with keep_value, and end_round does the rest, until it is over
  subroutine begin_cleaning(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    call sum_up(time, is_done)
    call take_memory()
    time_of_cleaning = time
    left = most_moved
    has_moved = .false.
    if (is_done) call start_marks()
  end subroutine begin_cleaning

  subroutine keep_value(hash)          ! if it is there
    character(len=1), intent(in) :: hash(:)
    logical :: is_there
    call mark_value(hash, is_there)
  end subroutine keep_value

  subroutine end_round(is_over, is_done)
    logical, intent(out) :: is_over, is_done
    logical :: is_any
    call mark_names(is_done)           ! after a move once more. If something is missing now, the disk keeps the state before
    if (has_moved .and. .not. is_done .and. trouble == 0) trouble = trouble_damage
    if (has_moved .and. is_done) call renew(time_of_cleaning, is_done)
    is_any = .false.
    if (is_done) call choose_regions(left, is_any)
    if (is_any) call empty_regions(is_done)
    has_moved = has_moved .or. is_any
    is_over = .not. is_any .or. .not. is_done
    if (is_over) call end_marks()
    if (.not. is_over) call start_marks()
  end subroutine end_round

  subroutine give_up_cleaning()        ! the disk keeps the state before. After a move the store takes no changes until it is opened again
    if (has_moved .and. trouble == 0) trouble = trouble_damage
    call end_marks()
  end subroutine give_up_cleaning

  subroutine take_memory()
    if (allocated(folder)) return
    allocate (folder(32*folder_limit), alive(region_count), is_filled(region_count), is_going(region_count))
  end subroutine take_memory

  ! After recover_store the store takes changes again. The search has found old packs too. If all that the names lead to is there,
  ! packs without any of it go. If something is missing, all stay
  subroutine restart(time, is_done)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    logical :: is_whole
    integer :: i
    call take_memory()
    call start_marks()
    call mark_names(is_whole)
    is_done = .true.
    do i = 1, pack_count
      if (.not. is_whole .or. .not. is_done) exit
      if (p(i)%address == 0 .or. p(i)%alive > 0) cycle
      call empty_pack(i, is_done)
      if (is_done) call drop_pack(i)
    end do
    call end_marks()
    if (is_done) call go_on_after_recovery(time, is_done)
  end subroutine restart

  ! ------ Marking

  subroutine mark_names(is_done)       ! what they lead to
    logical, intent(out) :: is_done
    character(len=1) :: text(100), hash(32)
    integer :: i, length, kind
    integer(int64) :: time
    folders = 0
    is_done = trouble == 0
    do i = 1, name_count
      if (.not. is_done) return
      call name_at(i, text, length, kind, hash, time)
      if (kind == names_value) call mark_value(hash, is_done)
      if (kind == names_map) call mark_map(hash, .false., is_done)
      if (kind == names_folder) call add_folder(hash, is_done)
      if (kind == names_layers) call mark_layers(hash, is_done)
      do while (is_done .and. folders > 0)
        call copy_part(folder, 32*folders - 31, hash, 1, 32)
        folders = folders - 1
        call mark_map(hash, .true., is_done)
      end do
    end do
  end subroutine mark_names

  subroutine mark_value(hash, is_done) ! and its pieces
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    type(value_place) :: place
    character(len=1) :: line(40)
    integer :: i
    call find_value(hash, place, is_done)
    is_done = is_done .and. place%kind /= 0
    if (.not. is_done) return
    if (place%kind /= kind_pieces) then
      call mark(hash, is_alive, is_done)
      return
    end if
    if (mark_of(hash) == is_read) return
    call mark(hash, is_read, is_done)
    do i = 0, place%size/40 - 1
      if (is_done) call read_record(place, 40*i, line, is_done)
      if (is_done) call mark(line(1:32), is_alive, is_done)
      if (.not. is_done) return
    end do
  end subroutine mark_value

  subroutine add_folder(hash, is_done) ! once, also if several places lead to it
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    is_done = .true.
    if (mark_of(hash) == is_read) return
    call mark(hash, is_read, is_done)
    if (.not. is_done) return
    is_done = folders < folder_limit
    if (.not. is_done) return
    folders = folders + 1
    call copy_part(hash, 1, folder, 32*folders - 31, 32)
  end subroutine add_folder

  subroutine mark_layers(hash, is_done)
    character(len=1), intent(in) :: hash(:)
    logical, intent(out) :: is_done
    character(len=1) :: list(layer_limit*list_line)
    integer :: i, count
    call mark_value(hash, is_done)
    if (is_done) call read_layer_list(hash, list, count, is_done)
    if (.not. is_done) return
    do i = 1, count
      if (is_done) call mark_map(list(list_line*(i - 1) + 1:list_line*(i - 1) + 32), .false., is_done)
    end do
  end subroutine mark_layers

  subroutine mark_map(root, is_folder, is_done)      ! reading a map marks its nodes, see maps.f90
    character(len=1), intent(in) :: root(:)
    logical, intent(in) :: is_folder
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    integer :: at
    integer(int64) :: mode
    call open_map(reader, root, is_done)
    do while (is_done)
      call next_in_map(reader, is_done)
      if (.not. is_done .or. reader%kind == -1) return
      if (reader%kind /= hashed) cycle
      at = 1
      mode = 0
      if (is_folder) at = 25                         ! behind mode, time and size
      if (is_folder) mode = number_at(reader%rest, 1)
      call copy_part(reader%rest, at, hash, 1, 32)
      if (iand(mode, int(format_bits, int64)) == folder_bits) then
        call add_folder(hash, is_done)
      else
        call mark_value(hash, is_done)
      end if
    end do
  end subroutine mark_map

  ! ------ Moving

  ! Regions with the least alive, as many as surely fit into half of the free ones
  subroutine choose_regions(left, is_any)
    integer(int64), intent(inout) :: left            ! so much may still move
    logical, intent(out) :: is_any
    integer :: i, j, r, best
    integer(int64) :: room
    do r = 1, region_count
      alive(r) = 0
      is_filled(r) = .false.
      is_going(r) = .false.
    end do
    do i = 1, pack_count
      if (p(i)%address == 0) cycle     ! alive counts records before they were compressed
      call fill_region(p(i)%address, min(int(p(i)%size, int64), p(i)%alive*p(i)%size/max(1, p(i)%records)))
    end do
    do i = 1, size(values_index%r)
      do j = values_index%r(i)%first, values_index%r(i)%first + values_index%r(i)%count - 1
        r = values_index%list(j)
        call fill_region(values_index%f(r)%address, int(file_size(values_index%f(r)%entries), int64))
      end do
    end do
    is_any = .false.
    room = (free_regions - kept_regions)*region_size/2
    ! A full disk with little alive in every region would stay full otherwise, as after a recovery. Index files need room too
    if (free_regions <= kept_regions) room = (free_regions*region_size + rest_of_region(for_packs))/4
    room = min(left, room)
    do
      best = 0
      do r = 1, region_count
        if (.not. is_filled(r) .or. is_going(r) .or. is_being_written(r)) cycle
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

  subroutine fill_region(address, bytes)
    integer(int64), intent(in) :: address, bytes
    integer :: r
    r = region_of(address) + 1
    is_filled(r) = .true.
    alive(r) = alive(r) + bytes
  end subroutine fill_region

  subroutine empty_regions(is_done)
    logical, intent(out) :: is_done
    integer :: i, r
    is_done = .true.
    do i = 1, pack_count
      if (p(i)%address == 0 .or. .not. is_done) cycle
      if (is_going(region_of(p(i)%address) + 1)) call empty_pack(i, is_done)
    end do
    if (.not. is_done) return
    call write_pack()
    do i = 1, pack_count
      if (p(i)%address == 0 .or. trouble /= 0) cycle
      if (is_going(region_of(p(i)%address) + 1)) call drop_pack(i)
    end do
    do r = 1, region_count
      if (is_going(r) .and. is_done) call move_index_files(values_index, (r - 1)*region_size, r*region_size, is_done)
    end do
    is_done = is_done .and. trouble == 0
  end subroutine empty_regions

  subroutine empty_pack(n, is_done)    ! what is alive moves to another one, the index forgets the rest
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    character(len=1) :: hash(32)
    type(value_place) :: entry, place
    integer :: i, count, at
    integer(int64) :: written
    call open_pack_table(n, count, at, written, is_done)
    do i = 1, count
      if (is_done) call read_pack_entry(n, at + (i - 1)*pack_entry, hash, entry, is_done)
      if (is_done) call find_value(hash, place, is_done)
      if (.not. is_done) return
      if (place%kind == 0 .or. place%pack /= n) cycle             ! it stands somewhere else
      if (place%frame /= entry%frame .or. place%position /= entry%position) cycle
      if (mark_of(hash) > 0) then
        call move_value(hash, place, p(n)%holds_nodes, is_done)
      else
        place%kind = 0
        place%pack = 0
        call enter_place(hash, place)
        is_done = trouble == 0
      end if
    end do
  end subroutine empty_pack
end module cleaning
