! Folders and the history. Entries come, change and go in a random order. Afterwards the main folder has to be the map that arises when
! all entries are written once in their order, because equal maps are the same value.
program test_folders
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: open_disk, random
  use byte_numbers, only: put_number, are_equal, copy_part
  use writing, only: trouble
  use values, only: put_value
  use maps, only: map_writer, start_map, end_map
  use key_pages, only: memory_blocks, by_password
  use store, only: make_store
  use folders, only: entry, read_entry, add_entry, find_entry, change_entry, is_folder, is_file, is_link, is_valid_path
  use states, only: find_state, find_files, save_files, keep_state, can_be_kept, forget_states, shorten_history
  use checks, only: check, note
  implicit none
  type(map_writer) :: writer
  integer, parameter :: names = 40, folder_time = 7
  integer(int64), parameter :: hour = 3600000000000_int64
  character(len=1) :: password(4), recovery(32), root(32), empty(32), wanted(32), path(20)
  type(entry) :: e, found
  integer :: seed(3*names)             ! of each file in the main folder and two others, 0: it is not there
  integer :: i, k, turn, length
  logical :: is_done
  do i = 1, 32
    recovery(i) = 'r'
    password(mod(i, 4) + 1) = 'p'
  end do
  memory_blocks = 64
  call open_disk(536870912)
  call make_store(by_password, password, 4, recovery, 5_int64, is_done)
  call check(is_done, 'store')
  call check_paths()
  do k = 1, 3
    do i = 1, names
      seed((k - 1)*names + i) = 0
    end do
  end do
  call start_map(writer)
  call end_map(writer, empty, is_done)
  call copy_part(empty, 1, root, 1, 32)
  call add_folder(2)
  call add_folder(3)
  do turn = 1, 600
    i = 1 + random(names)
    k = 1 + random(3)
    seed((k - 1)*names + i) = random(3)*(1 + random(1000))
    call make_path(k, i, path, length)
    call make_file(seed((k - 1)*names + i), e)
    call change_entry(root, path(1:length), e, int(folder_time, int64), root, is_done)
    call check(is_done, 'change of an entry')
  end do
  call write_all(wanted)
  call check(are_equal(root, wanted), 'the same map as when it is written once')
  do k = 1, 3
    do i = 1, names
      call make_path(k, i, path, length)
      call find_entry(root, path(1:length), found, is_done)
      call check(is_done .and. (found%is_there .eqv. seed((k - 1)*names + i) > 0), 'entry')
      if (seed((k - 1)*names + i) == 0) cycle
      call make_file(seed((k - 1)*names + i), e)
      call check(found%length == e%length .and. found%mode == e%mode .and. found%time == e%time .and. &
        (found%is_small .eqv. e%is_small), 'what an entry says')
      if (e%is_small) call check(are_equal(found%small(1:int(e%length)), e%small(1:int(e%length))), 'a small content')
      if (.not. e%is_small) call check(are_equal(found%hash, e%hash), 'the hash of a content')
    end do
  end do
  call missing()
  call note('  folders')
  call history()
  call note('  history')
  call note('folders are right')

contains

  subroutine set_path(text, path, length)
    character(len=*), intent(in) :: text
    character(len=1), intent(inout) :: path(:)
    integer, intent(out) :: length
    integer :: i
    length = len(text)
    do i = 1, length
      path(i) = text(i:i)
    end do
  end subroutine set_path

  subroutine check_paths()
    call check_path('', .true.)
    call check_path('a', .true.)
    call check_path('a/.b/c..', .true.)
    call check_path('...', .true.)
    call check_path('/a', .false.)
    call check_path('a/', .false.)
    call check_path('a//b', .false.)
    call check_path('.', .false.)
    call check_path('a/..', .false.)
    call check_path('../b', .false.)
  end subroutine check_paths

  subroutine check_path(text, is_right)
    character(len=*), intent(in) :: text
    logical, intent(in) :: is_right
    call set_path(text, path, length)
    call check(is_valid_path(path(1:length)) .eqv. is_right, 'the form of a path')
  end subroutine check_path

  subroutine make_path(k, i, path, length)           ! f07, d/f07 or d/e/f07
    integer, intent(in) :: k, i
    character(len=1), intent(inout) :: path(:)
    integer, intent(out) :: length
    if (k == 1) length = 0
    if (k == 2) call set_path('d/', path, length)
    if (k == 3) call set_path('d/e/', path, length)
    path(length + 1) = 'f'
    path(length + 2) = achar(48 + i/10)
    path(length + 3) = achar(48 + mod(i, 10))
    length = length + 3
  end subroutine make_path

  subroutine make_file(s, e)           ! 0: none
    integer, intent(in) :: s
    type(entry), intent(inout) :: e
    character(len=1) :: b(2000)
    integer :: i
    e%is_there = s > 0
    if (s == 0) return
    e%mode = is_file + 420
    if (mod(s, 5) == 0) e%mode = is_link + 511
    e%time = s*1000_int64
    e%length = mod(s, 150)
    if (mod(s, 3) == 0) e%length = s
    e%is_small = e%length <= 72
    do i = 1, int(e%length)
      b(i) = achar(mod(s + i, 256))
      if (e%is_small) e%small(i) = b(i)
    end do
    if (e%is_small) return
    call put_value(b(1:int(e%length)), e%hash)
    call check(trouble == 0, 'content')
  end subroutine make_file

  subroutine make_folder(hash, e)
    character(len=1), intent(in) :: hash(:)
    type(entry), intent(inout) :: e
    e%is_there = .true.
    e%is_small = .false.
    e%mode = is_folder + 493
    e%time = folder_time
    e%length = 0
    call copy_part(hash, 1, e%hash, 1, 32)
  end subroutine make_folder

  subroutine add_folder(k)
    integer, intent(in) :: k
    if (k == 2) call set_path('d', path, length)
    if (k == 3) call set_path('d/e', path, length)
    call make_folder(empty, e)
    call change_entry(root, path(1:length), e, int(folder_time, int64), root, is_done)
    call check(is_done, 'a new folder')
  end subroutine add_folder

  subroutine write_all(hash)           ! from the lowest folder up
    character(len=1), intent(inout) :: hash(:)
    character(len=1) :: name(20)
    integer :: k, i, length
    logical :: is_done
    do k = 3, 1, -1
      call start_map(writer)
      if (k < 3) call make_folder(hash, e)
      name(1) = achar(ichar('f') - k)  ! d in the main folder, e below it, both before the files
      if (k == 1) name(1) = 'd'
      if (k == 2) name(1) = 'e'
      if (k < 3) call add_entry(writer, name(1:1), e)
      do i = 1, names
        if (seed((k - 1)*names + i) == 0) cycle
        call make_path(1, i, name, length)
        call make_file(seed((k - 1)*names + i), e)
        call add_entry(writer, name(1:length), e)
      end do
      call end_map(writer, hash, is_done)
      call check(is_done, 'a folder that is written once')
    end do
  end subroutine write_all

  subroutine missing()
    call set_path('d/x/y', path, length)
    call find_entry(root, path(1:length), found, is_done)
    call check(is_done .and. .not. found%is_there, 'nothing is below a folder that does not exist')
    call make_file(5, e)
    call change_entry(root, path(1:length), e, 1_int64, wanted, is_done)
    call check(.not. is_done, 'and nothing can be written there')
    call find_entry(root, path(1:0), found, is_done)
    call check(is_done .and. found%is_there .and. are_equal(found%hash, root), 'the empty path is the main folder')
  end subroutine missing

  ! 28 February 2030, 10:59, is 1898506740 s after 1970, see date(1)
  subroutine history()
    integer(int64), parameter :: start = 1898506740000000000_int64
    character(len=1) :: hash(32)
    integer(int64) :: time
    logical :: is_shorter
    call save_files(root, start, is_done)
    call check(is_done, 'the first state')
    call save_files(empty, start + hour, is_done)
    call check_state('hour-10', root, .true.)
    call check_state('files', empty, .true.)
    call check_state('day-28', root, .false.)
    call save_files(root, start + 14*hour, is_done)              ! 00:59 on 1 March
    call check_state('day-28', empty, .true.)
    call check_state('hour-11', empty, .true.)
    call check_state('day-29', empty, .false.)
    call set_path('files', path, length)
    call check(.not. can_be_kept(path(1:length)), 'the name of the present files is taken')
    call set_path('filet', path, length)
    call keep_state(path(1:length), empty, start, is_done)
    call check(is_done, 'a state with a name of its own')
    call shorten_history(start + 15*hour, is_shorter)
    call check(is_shorter, 'the history becomes shorter')
    call check_state('hour-10', root, .false.)       ! two of three, the oldest first. Two have the same time
    call check_state('filet', empty, .true.)
    call forget_states('file')
    call check_state('filet', empty, .false.)
    call find_files(hash, time, is_done)
    call check(.not. is_done, 'also the present files, if someone wants that')
  end subroutine history

  subroutine check_state(text, wanted, is_there)
    character(len=*), intent(in) :: text
    character(len=1), intent(in) :: wanted(:)
    logical, intent(in) :: is_there
    character(len=1) :: hash(32)
    integer(int64) :: time
    logical :: is_found
    call set_path(text, path, length)
    call find_state(path(1:length), hash, time, is_found)
    call check(is_found .eqv. is_there, text)
    if (is_found) call check(are_equal(hash, wanted), text)
  end subroutine check_state
end program test_folders
