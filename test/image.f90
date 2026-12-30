! Writes a small store for test/format.py, which reads it with its own program, see show_disk.
program test_image
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: open_disk, show_disk
  use values, only: start_value, add_to_value, end_value
  use maps, only: map_writer, start_map, add_to_map, end_map, inline, hashed
  use key_pages, only: memory_blocks, by_password
  use names, only: set_name, names_value, names_map, names_folder
  use store, only: make_store, commit, sum_up
  use byte_numbers, only: put_number, copy_part
  use checks, only: check
  implicit none
  type(map_writer) :: writer
  character(len=1) :: long_key(1000)
  character(len=1) :: password(4), recovery(32), hash(32), text(5), rest(8), entry(96), third(32)
  character(len=1), allocatable :: b(:)
  integer, parameter :: sizes(4) = [0, 70000, 600000, 9000000]
  integer(int64) :: y
  integer :: i, n, x, turn
  logical :: is_done
  do i = 1, 32
    recovery(i) = 'r'
    password(mod(i, 4) + 1) = 'p'
  end do
  memory_blocks = 64
  allocate (b(9000000))
  y = 1
  do i = 1, size(b)
    y = mod(y*48271, 2147483647_int64)                           ! Park, Miller, Stockmeyer (1993)
    b(i) = achar(int(mod(y/8, 256_int64)))
  end do
  call open_disk(536870912)
  call make_store(by_password, password, 4, recovery, 5_int64, is_done)
  call check(is_done, 'store')
  text(1) = 'n'
  do turn = 1, 4                       ! a start record after the second. So values stand in packs, index files and changes
    call start_value(int(sizes(turn), int64))
    call add_to_value(b(1:sizes(turn)))
    call end_value(hash, is_done)
    call check(is_done, 'value')
    text(2) = achar(48 + turn)
    call set_name(text(1:2), names_value, hash)
    if (turn == 3) call copy_part(hash, 1, third, 1, 32)
    if (turn == 2) call sum_up(5_int64 + turn, is_done)
    if (turn /= 2) call commit(5_int64 + turn, is_done)
    call check(is_done, 'change')
  end do
  do i = 6, size(long_key)
    long_key(i) = '-'
  end do
  call start_map(writer)
  do i = 1, 3000
    call put_number(rest, 1, int(i, int64))
    x = i
    do n = 5, 2, -1
      text(n) = achar(48 + mod(x, 10))
      x = x/10
    end do
    call copy_part(text, 1, long_key, 1, 5)
    call add_to_map(writer, long_key(1:5 + mod(i, 7)*150), inline, rest)    ! so that nodes also end because they are full
  end do
  call end_map(writer, hash, is_done)
  call check(is_done, 'map')
  text(2) = 'm'
  call set_name(text(1:2), names_map, hash)
  call commit(10_int64, is_done)
  call check(is_done, 'change with a map')
  call make_folders()
  call show_disk()

contains

  ! For tools/rescue.f90: a file of 5 bytes, one of 600000, a link and 1200 folders with one file each
  subroutine make_folders()
    character(len=1) :: inner(32)
    integer :: folder, digit, left
    call start_map(writer)
    call start_entry(33188, 5)         ! 100644
    call add_to_map(writer, text(1:1), inline, entry(1:29))
    call end_map(writer, inner, is_done)
    call check(is_done, 'inner folder')
    call start_map(writer)
    text(1) = 'a'
    call start_entry(33188, 5)
    call add_to_map(writer, text(1:1), inline, entry(1:29))
    text(1) = 'b'
    call start_entry(33256, 600000)    ! 100750
    call put_hash(third)
    call add_to_map(writer, text(1:1), hashed, entry(1:56))
    text(1) = 'f'
    call start_entry(16832, 0)         ! 040700
    call put_hash(inner)
    do folder = 1, 1200
      left = folder
      do digit = 5, 2, -1
        text(digit) = achar(48 + mod(left, 10))
        left = left/10
      end do
      call add_to_map(writer, text, hashed, entry(1:56))
    end do
    text(1) = 'l'
    call start_entry(41471, 1)         ! 120777, to a
    entry(25) = 'a'
    call add_to_map(writer, text(1:1), inline, entry(1:25))
    call end_map(writer, hash, is_done)
    call check(is_done, 'folder')
    text(1) = 'f'
    call set_name(text(1:1), names_folder, hash)
    call commit(11_int64, is_done)
    call check(is_done, 'last change')
  end subroutine make_folders

  subroutine start_entry(mode, length)
    integer, intent(in) :: mode, length
    integer :: k
    do k = 1, 96
      entry(k) = achar(0)
    end do
    call put_number(entry, 1, int(mode, int64))
    call put_number(entry, 17, int(length, int64))
    do k = 25, 29
      entry(k) = 'x'
    end do
  end subroutine start_entry

  subroutine put_hash(h)
    character(len=1), intent(in) :: h(:)
    integer :: k
    do k = 1, 32
      entry(24 + k) = h(k)
    end do
  end subroutine put_hash
end program test_image
