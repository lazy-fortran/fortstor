! Writes a small store for test/format.py, which reads it with its own program, see show_disk.
program test_image
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: open_disk, show_disk
  use values, only: start_value, add_to_value, end_value, put_value, value_hash
  use maps, only: start_map, add_to_map, end_map, inline
  use key_pages, only: memory_blocks
  use store, only: make_store, set_name, commit, sum_up, names_value, names_map
  use byte_numbers, only: put_number
  use checks, only: check
  implicit none
  character(len=1) :: password(4), recovery(32), hash(32), text(5), rest(8)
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
  call open_disk(402653184)
  call make_store(password, 4, recovery, 5_int64, is_done)
  call check(is_done, 'store')
  text(1) = 'n'
  do turn = 1, 4                       ! a start record after the second. So values stand in packs, index files and changes
    call start_value(int(sizes(turn), int64))
    call add_to_value(b(1:sizes(turn)))
    call end_value(n)
    call value_hash(n, hash)
    text(2) = achar(48 + turn)
    call set_name(text(1:2), names_value, hash)
    if (turn == 2) call sum_up(5_int64 + turn, is_done)
    if (turn /= 2) call commit(5_int64 + turn, is_done)
    call check(is_done, 'change')
  end do
  call start_map()
  do i = 1, 3000
    call put_number(rest, 1, int(i, int64))
    x = i
    do n = 5, 2, -1
      text(n) = achar(48 + mod(x, 10))
      x = x/10
    end do
    call add_to_map(text, inline, rest)
  end do
  call end_map(hash, is_done)
  call check(is_done, 'map')
  text(2) = 'm'
  call set_name(text(1:2), names_map, hash)
  call commit(10_int64, is_done)
  call check(is_done, 'last change')
  call show_disk()
end program test_image
