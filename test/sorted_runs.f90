! The index against a plain list of what it has to contain, through crashes, a full disk and damaged blocks
program test_sorted_runs
  use, intrinsic :: iso_fortran_env, only: int64
  use checks, only: check, note
  use byte_numbers, only: number_at, put_number
  use index_files, only: open_places, keep_place, free_others, damage_place, repair_places, writes_left
  use sorted_runs, only: index_table, make_index_table, add_entry, find_entry, is_index_full, save_index_table, &
                         load_index_table, saved_size, entry_count, file_size
  use merges, only: flush_entries
  implicit none
  integer, parameter :: key_limit = 40000, memory = 500, places = 260, blocks = 2
  type(index_table) :: t
  integer(int64) :: now(key_limit), safe(key_limit)
  character(len=1), allocatable :: saved(:)
  integer :: saved_length
  integer(int64) :: state = 88172645463325252_int64
  logical :: has_equal_starts

  call make_index_table(t, memory, blocks, places, 20)
  call open_places(places, file_size(1634 + (blocks - 1)*1638))
  allocate (saved(200000))
  has_equal_starts = .false.
  call test_all()
  call test_damage()
  call test_broken_list()
  has_equal_starts = .true.            ! more entries with the same first 8 bytes than a block has
  call test_all()
  call note('sorted_runs: ok')

contains

  function random(limit) result(r)     ! from 0 to limit - 1. Marsaglia, Xorshift RNGs (2003)
    integer, intent(in) :: limit
    integer :: r
    state = ieor(state, ishft(state, 13))
    state = ieor(state, ishft(state, -7))
    state = ieor(state, ishft(state, 17))
    r = int(mod(iand(state, 4294967295_int64), int(limit, int64)))
  end function random

  function part(key, i) result(r)      ! of its hash
    integer, intent(in) :: key, i
    integer(int64) :: r
    integer :: j
    r = int(key, int64)*8 + i
    if (has_equal_starts .and. i == 1) r = mod(key, 5)
    r = ieor(r, 6148914691236517205_int64)
    do j = 1, 3
      r = ieor(r, ishft(r, 13))
      r = ieor(r, ishft(r, -7))
      r = ieor(r, ishft(r, 17))
    end do
  end function part

  subroutine look(key, is_done)
    integer, intent(in) :: key
    logical, intent(out) :: is_done
    integer(int64) :: a, b
    call find_entry(t, part(key, 1), part(key, 2), part(key, 3), a, b, is_done)
    if (.not. is_done) return
    call check(a == now(key), 'an entry has the wrong value')
    if (a /= 0) call check(b == 7*a + key, 'an entry has the wrong second value')
  end subroutine look

  subroutine look_at_all()             ! at every sixth, from another one each time
    integer :: key
    logical :: is_done
    do key = 1 + random(6), key_limit, 6
      call look(key, is_done)
      call check(is_done, 'an entry cannot be read')
    end do
  end subroutine look_at_all

  subroutine save_all()                ! as a start record does
    integer :: i, j, at
    saved_length = saved_size(t)
    call check(saved_length <= size(saved), 'the list is too long')
    call save_index_table(t, saved(1:saved_length))
    at = 12*48
    do i = 1, 108
      j = int(number_at(saved, at + 1))
      at = at + 8
      do while (j > 0)
        call keep_place(number_at(saved, at + 33))
        at = at + 72
        j = j - 1
      end do
    end do
    call free_others()
    do i = 1, key_limit
      safe(i) = now(i)
    end do
  end subroutine save_all

  subroutine crash()
    integer :: i
    logical :: is_done
    writes_left = -1
    call load_index_table(t, saved(1:saved_length), is_done)
    call check(is_done, 'the list cannot be loaded')
    do i = 1, key_limit
      now(i) = safe(i)
    end do
  end subroutine crash

  subroutine change(key, a, is_done)
    integer, intent(in) :: key
    integer(int64), intent(in) :: a
    logical, intent(out) :: is_done
    is_done = .true.
    if (is_index_full(t)) then
      call flush_entries(t, is_done)
      if (random(3) == 0 .and. is_done) call save_all()
      if (.not. is_done) return
    end if
    call add_entry(t, part(key, 1), part(key, 2), part(key, 3), a, 7*a + key)
    now(key) = a
  end subroutine change

  subroutine test_all()
    integer :: i, turn, key, crashes
    logical :: is_done
    do i = 1, key_limit
      now(i) = 0
    end do
    call flush_entries(t, is_done)
    call forget_all()
    crashes = 0
    do turn = 1, 200000
      key = random(key_limit) + 1
      if (turn > 100000) key = random(key_limit/4) + 1           ! many changes of the same ones
      if (random(4) == 0) call change(key, 0_int64, is_done)
      if (random(4) > 0) call change(key, int(turn, int64), is_done)
      if (random(10000) == 0) writes_left = random(6)
      if (random(20000) == 0 .or. .not. is_done) then
        crashes = crashes + 1
        call crash()
      end if
      if (random(5) > 0) cycle
      call look(random(key_limit) + 1, is_done)
      call check(is_done, 'an entry cannot be read')
    end do
    call check(crashes > 10, 'too few crashes')
    writes_left = -1
    call look_at_all()
    call flush_entries(t, is_done)
    call check(is_done, 'the last flush fails')
    call save_all()
    call crash()
    call look_at_all()
    call check(entry_count(t) < 3*key_limit, 'old entries are not removed')
  end subroutine test_all

  subroutine forget_all()              ! an empty list
    integer :: i
    logical :: is_done
    saved_length = 12*48 + 108*8
    do i = 1, saved_length
      saved(i) = achar(0)
    end do
    call load_index_table(t, saved(1:saved_length), is_done)
    call check(is_done, 'an empty list cannot be loaded')
    call save_all()
  end subroutine forget_all

  subroutine test_damage()             ! an entry is right or cannot be read. It never seems to be missing
    integer :: i, turn, failures
    logical :: is_done
    failures = 0
    do turn = 1, 20
      call crash()                     ! forgets fences and filters
      do i = 1, places
        if (random(2) == 0) call damage_place(i, random(3))
      end do
      do i = 1, 2000
        call look(random(key_limit) + 1, is_done)
        if (.not. is_done) failures = failures + 1
      end do
      call repair_places()
    end do
    call check(failures > 100, 'damage is not noticed')
    call look_at_all()
  end subroutine test_damage

  subroutine test_broken_list()        ! loading ends, with or without an error
    integer :: i, turn, at
    integer(int64) :: old
    logical :: is_done
    do turn = 1, 3000
      at = 8*random(saved_length/8) + 1
      old = number_at(saved, at)
      call put_number(saved, at, ieor(old, ishft(1_int64, random(64))))
      call load_index_table(t, saved(1:saved_length), is_done)
      call put_number(saved, at, old)
    end do
    do i = 1, saved_length - 1, 37
      call load_index_table(t, saved(1:i), is_done)
      call check(.not. is_done, 'a list that is cut off is taken')
    end do
    call crash()
    call look_at_all()
  end subroutine test_broken_list
end program test_sorted_runs
