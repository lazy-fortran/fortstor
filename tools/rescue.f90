! Copies the files of a store to a folder on Linux: rescue DISK [FOLDER [STATE]]
! DISK is a stick or an image of one and is only read. Without FOLDER the states are listed. The usual state is files.
! Whatever can be read is copied. What cannot is named, and the exit code is then 1.
program rescue
  use, intrinsic :: iso_fortran_env, only: int64, error_unit
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
  use store_disk, only: open_disk
  use key_pages, only: by_password, by_recovery
  use names, only: name_count, name_at, names_folder
  use envelopes, only: format_version
  use store, only: open_store, find_version
  use recovery, only: recover_store
  use values, only: has_value, value_size, read_value
  use maps, only: map_reader, open_map, next_in_map
  use folders, only: entry, read_entry, is_folder, is_file, is_link, format_bits
  implicit none
  interface
    function make_folder(path, mode) bind(c, name='mkdir') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function make_folder
    function make_link(target, path) bind(c, name='symlink') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: target(*), path(*)
      integer(c_int) :: r
    end function make_link
    function set_mode(path, mode) bind(c, name='chmod') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function set_mode
  end interface

  integer, parameter :: part = 1048576
  type :: folder
    character(len=:), allocatable :: path
    character(len=1) :: hash(32)
    integer :: mode
  end type folder
  type(folder), allocatable :: waiting(:), more(:)
  type(folder) :: this
  integer :: count, next, files = 0, damaged = 0
  character(len=:), allocatable :: goal
  character(len=1) :: root(32)

  call open_disk_and_store()
  if (command_argument_count() < 2) then
    call list_states()
    stop
  end if
  goal = argument(2)
  call find_state(root)
  if (make_folder(goal//c_null_char, int(o'700', c_int)) /= 0) call give_up('cannot make the new folder '//goal)
  allocate (waiting(1000))
  waiting(1) = folder(goal, root, int(o'700'))
  count = 1
  next = 0
  do while (next < count)
    next = next + 1
    this = waiting(next)               ! a copy, because the list moves when it grows
    call copy_folder(this%path, this%hash)
  end do
  do next = count, 1, -1               ! last, because a folder may forbid writing
    if (set_mode(waiting(next)%path//c_null_char, int(waiting(next)%mode, c_int)) /= 0) call note_damage(waiting(next)%path)
  end do
  print '(i0, a, i0, a, i0, a)', files, ' files in ', count, ' folders, ', damaged, ' damaged'
  if (damaged > 0) stop 1

contains

  function argument(n) result(r)
    integer, intent(in) :: n
    character(len=:), allocatable :: r
    integer :: length
    call get_command_argument(n, length=length)
    allocate (character(len=length) :: r)
    call get_command_argument(n, r)
  end function argument

  subroutine give_up(why)
    character(len=*), intent(in) :: why
    write (error_unit, '(a)') 'rescue: '//why
    stop 2
  end subroutine give_up

  subroutine note_damage(path)
    character(len=*), intent(in) :: path
    damaged = damaged + 1
    write (error_unit, '(a)') 'damaged: '//path
  end subroutine note_damage

  subroutine open_disk_and_store()
    character(len=1000) :: line
    character(len=1) :: secret(1000)
    integer :: i, length, status, kind, version
    logical :: is_there, is_right, is_done
    if (command_argument_count() < 1) call give_up('rescue DISK [FOLDER [STATE]]')
    call open_disk(argument(1), is_there)
    if (.not. is_there) call give_up('there is no store on '//argument(1)//', or it cannot be read')
    call find_version(version)
    if (version > 0 .and. version /= format_version) &
      call give_up('the store has version '//achar(48 + version)//' of the format, '// &
                   'this program reads only '//achar(48 + format_version))
    write (error_unit, '(a)') 'Password or recovery key:'
    call execute_command_line('stty -echo 2>/dev/null', exitstat=status)
    read (*, '(a)', iostat=status) line
    call execute_command_line('stty echo 2>/dev/null', exitstat=i)
    if (status /= 0) line = ' '
    length = max(1, len_trim(line))    ! a new store of FortOS has one space until somebody chooses a password
    do i = 1, length
      secret(i) = line(i:i)
    end do
    do kind = by_password, by_recovery
      call open_store(kind, secret(1:length), length, is_right, is_done)
      if (is_right) exit
    end do
    if (.not. is_right) call give_up('neither the password nor the recovery key')
    if (is_done) return
    write (error_unit, '(a)') 'The store is damaged. Searching the whole disk for what is left.'
    call recover_store(kind, secret(1:length), length, is_right, is_done)
    if (.not. is_done) call give_up('no state of files is left')
  end subroutine open_disk_and_store

  subroutine list_states()
    character(len=1) :: text(100), hash(32)
    integer :: i, length, kind
    integer(int64) :: time
    do i = 1, name_count
      call name_at(i, text, length, kind, hash, time)
      if (kind == names_folder) print '(100a)', text(1:length)
    end do
  end subroutine list_states

  subroutine find_state(hash)
    character(len=1), intent(out) :: hash(32)
    character(len=1) :: text(100)
    character(len=:), allocatable :: wanted
    integer :: i, length, kind
    integer(int64) :: time
    wanted = 'files'
    if (command_argument_count() > 2) wanted = argument(3)
    do i = 1, name_count
      call name_at(i, text, length, kind, hash, time)
      if (kind == names_folder .and. joined(text(1:length)) == wanted) return
    end do
    call give_up('there is no state '//wanted)
  end subroutine find_state

  function joined(b) result(r)
    character(len=1), intent(in) :: b(:)
    character(len=size(b)) :: r
    integer :: i
    do i = 1, size(b)
      r(i:i) = b(i)
    end do
  end function joined

  subroutine copy_folder(path, hash)
    character(len=*), intent(in) :: path
    character(len=1), intent(in) :: hash(32)
    character(len=:), allocatable :: name
    type(entry) :: e
    type(map_reader) :: r
    logical :: is_done
    call open_map(r, hash, is_done)
    do while (is_done)
      call next_in_map(r, is_done)
      if (.not. is_done .or. r%kind == -1) exit
      call read_entry(r%kind, r%rest, r%rest_length, e)
      if (.not. e%is_there) cycle
      name = joined(r%key(1:r%key_length))
      if (name == '.' .or. name == '..' .or. index(name, '/') > 0) cycle
      select case (iand(e%mode, format_bits))
      case (is_folder)
        call add_folder(path//'/'//name, e%hash, iand(e%mode, 4095))
      case (is_file, is_link)
        call copy_file(path//'/'//name, e)
      end select
    end do
    if (.not. is_done) call note_damage(path)
  end subroutine copy_folder

  subroutine add_folder(path, hash, mode)
    character(len=*), intent(in) :: path
    character(len=1), intent(in) :: hash(32)
    integer, intent(in) :: mode
    if (make_folder(path//c_null_char, int(o'700', c_int)) /= 0) then
      call note_damage(path)
      return
    end if
    if (count == size(waiting)) then
      allocate (more(2*count))
      more(1:count) = waiting
      call move_alloc(more, waiting)
    end if
    count = count + 1
    waiting(count) = folder(path, hash, mode)
  end subroutine add_folder

  subroutine copy_file(path, e)
    character(len=*), intent(in) :: path
    type(entry), intent(in) :: e
    character(len=1), allocatable, save :: b(:)
    integer(int64) :: at, length
    integer :: now, file, status
    logical :: is_done
    if (.not. allocated(b)) allocate (b(part))
    length = e%length
    is_done = e%is_small
    if (.not. is_done) is_done = has_value(e%hash)
    if (e%is_small) b(1:int(length)) = e%small(1:int(length))
    if (iand(e%mode, format_bits) == is_link) then
      if (is_done .and. .not. e%is_small) call read_value(e%hash, 0_int64, b(1:int(length)), is_done)
      if (is_done) is_done = make_link(joined(b(1:int(length)))//c_null_char, path//c_null_char) == 0
      if (.not. is_done) call note_damage(path)
      return
    end if
    open (newunit=file, file=path, access='stream', form='unformatted', status='new', action='write', iostat=status)
    is_done = is_done .and. status == 0
    if (is_done .and. .not. e%is_small) is_done = value_size(e%hash) == length
    at = 0
    do while (is_done .and. at < length)
      now = int(min(length - at, int(part, int64)))
      if (.not. e%is_small) call read_value(e%hash, at, b(1:now), is_done)
      if (.not. is_done) exit
      write (file, iostat=status) b(1:now)
      is_done = status == 0
      at = at + now
    end do
    if (status == 0) close (file, iostat=status)
    if (set_mode(path//c_null_char, int(iand(e%mode, 4095), c_int)) /= 0) is_done = .false.
    files = files + 1
    if (.not. is_done .or. status /= 0) call note_damage(path)
  end subroutine copy_file
end program rescue
