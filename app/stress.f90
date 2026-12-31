! Writes made-up contents into an open store, each under an address of 80 letters in a layered map, or checks them:
! fortstor-stress FILE GIB write|check|read|missing|threads|once COUNT [LENGTH [CHANGE]]
! threads: CHANGE threads read at the same time, and none waits for the bucket or opens a frame with the lock.
! once: every COUNT-th content in order, CHANGE at a time, and none of them may stay in the file.
! With FORTSTOR_URL, FORTSTOR_BUCKET, FORTSTOR_REGION, FORTSTOR_KEY, FORTSTOR_SECRET, FORTSTOR_PREFIX and FORTSTOR_LOCAL_MIB in the
! environment everything lies in a bucket, and the file holds a limited part.
! May be killed at any moment. Afterwards everything up to the number that the name count leads to has to be there.
program stress
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
  use fortstd_parallel, only: background_t, background_start, background_wait, lock_t, lock_take, lock_give
  use free_reads, only: parcel, parcel_opener, find_parcel, open_parcel, load_parcels
  use cold_reads, only: disk_parts, only_present, take_missing, fetch_parts
  use store_disk, only: open_disk, open_layered_disk, close_disk, upload_disk, disk_use, bucket_place
  use byte_numbers, only: number_at, put_number, get_hash, are_equal
  use key_pages, only: without_key
  use names, only: find_name, set_name, name_at, names_value, names_layers
  use maps, only: hashed
  use nodes, only: rest_limit
  use layers, only: layered_map, new_layers, open_layers, change_layers, save_layers, find_in_layers
  use values, only: put_value, read_value, has_value, value_size, values_index
  use sorted_runs, only: entry_count
  use packs, only: pack_count
  use envelopes, only: format_version
  use store, only: make_store, find_version, open_store, commit, sum_up
  implicit none
  character(len=1) :: none(1) = ' ', text(5) = ['c', 'o', 'u', 'n', 't'], hash(32), number(8)
  character(len=1) :: pages(5) = ['p', 'a', 'g', 'e', 's'], map_hash(32), place(40), rest(rest_limit)
  type(layered_map), save :: addresses
  integer, parameter :: address_length = 80
  character(len=1), allocatable :: b(:), c(:)
  character(len=300) :: path, what
  integer(int64) :: count, last, done, i, ticks, rate, begin, opened, here, stored
  integer :: gib, length, batch, k, version
  logical :: is_right, is_done
  type(lock_t), save :: lock
  type :: reader
    integer(int64) :: seed = 0, rounds = 0, slow = 0            ! slow: reads that had to have the lock
    type(parcel_opener) :: opener
    integer(int64), allocatable :: ticks(:)
  end type reader

  call get_command_argument(1, path)
  gib = int(argument(2, 0_int64))
  call get_command_argument(3, what)
  count = argument(4, 0_int64)
  length = int(argument(5, 200_int64))
  batch = int(argument(6, 1000_int64))
  if (length < 2*address_length) error stop 'contents have to be longer than their address'
  allocate (b(2*length + 16), c(2*length + 16))
  call system_clock(begin, rate)
  call open_place(is_done)
  if (.not. is_done) error stop 'the file cannot be opened, or another program has it'
  call find_version(version)
  if (version > 0 .and. version /= format_version) error stop 'the store has another version of the format'
  call open_store(without_key, none, 0, is_right, is_done)
  if (.not. is_done .and. what == 'write') then
    call read_first(is_right)
    if (is_right) error stop 'the store is damaged'
    call make_store(without_key, none, 0, none, 1_int64, is_done)
  end if
  if (.not. is_done) error stop 'the store does not open'
  call system_clock(opened)
  last = present_count()
  call open_addresses()
  print '(a, f8.3, a, i0, a, i0, a, i0, a, i0)', 'opened in s: ', real(opened - begin, real64)/rate, '  count: ', last, &
    '  index entries: ', entry_count(values_index), '  packs: ', pack_count, '  layers: ', addresses%count
  if (what == 'write') call write_more()
  if (what == 'check') call check_some()
  if (what == 'read') call read_some(.false.)
  if (what == 'missing') call read_some(.true.)
  if (what == 'threads') call read_in_threads()
  if (what == 'once') call read_once()
  is_done = .true.
  if (what == 'write') call upload_disk(is_done)
  if (.not. is_done) error stop 'the upload fails'
  call disk_use(here, stored)
  if (what == 'write') print '(2(a, i0))', 'bytes here: ', here, '  in objects: ', stored
  call close_disk()

contains

  subroutine open_place(is_there)
    logical, intent(out) :: is_there
    type(bucket_place) :: place
    integer(int64) :: mib
    character(len=300) :: word
    call get_environment_variable('FORTSTOR_LOCAL_MIB', word)
    if (word == '') then
      call open_disk(trim(path), gib*1073741824_int64, is_there)
      return
    end if
    read (word, *) mib
    call get_setting('URL', place%url)
    call get_setting('BUCKET', place%name)
    call get_setting('REGION', place%region)
    call get_setting('KEY', place%key)
    call get_setting('SECRET', place%secret)
    call get_setting('PREFIX', place%prefix)
    call open_layered_disk(trim(path), gib*1073741824_int64, mib*1048576, place, is_there)
  end subroutine open_place

  subroutine get_setting(name, text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: text
    character(len=300) :: word
    call get_environment_variable('FORTSTOR_'//name, word)
    text = trim(word)
  end subroutine get_setting

  function argument(n, default) result(r)
    integer, intent(in) :: n
    integer(int64), intent(in) :: default
    integer(int64) :: r
    character(len=40) :: word
    integer :: status
    r = default
    if (command_argument_count() < n) return
    call get_command_argument(n, word)
    read (word, *, iostat=status) r
    if (status /= 0) error stop 'not a number'
  end function argument

  subroutine read_first(is_there)      ! something stands at one of the places of the start record
    use store_disk, only: read_disk
    logical, intent(out) :: is_there
    character(len=1) :: page(4096)
    logical :: is_read
    call read_disk(0_int64, page, is_read)
    is_there = page(1) == 'f'
    call read_disk(67108864_int64, page, is_read)
    is_there = is_there .or. page(1) == 'f'
  end subroutine read_first

  function present_count() result(r)
    integer(int64) :: r
    integer :: n, kind, found_length
    integer(int64) :: time
    character(len=1) :: found(100)
    r = 0
    n = find_name(text)
    if (n == 0) return
    call name_at(n, found, found_length, kind, hash, time)
    call read_value(hash, 0_int64, number, is_done)
    if (.not. is_done) error stop 'the value of a name is gone'
    r = number_at(number, 1)
  end function present_count

  subroutine open_addresses()
    integer :: n, kind, found_length
    integer(int64) :: time
    character(len=1) :: found(100)
    n = find_name(pages)
    call new_layers(addresses)
    if (n == 0) return
    call name_at(n, found, found_length, kind, map_hash, time)
    call open_layers(addresses, map_hash, is_done)
    if (.not. is_done) error stop 'the addresses are gone'
  end subroutine open_addresses

  subroutine make_content(i, n)        ! into b, from half the length to one and a half
    integer(int64), intent(in) :: i
    integer, intent(out) :: n
    integer(int64) :: x
    integer :: k
    x = ieor(i, 6148914691236517205_int64)
    do k = 1, 3
      call turn(x)
    end do
    n = length/2 + int(mod(ishft(x, -8), int(length + 1, int64)))
    do k = 1, n, 16                    ! letters, so that it can be compressed to about half
      call turn(x)
      call put_letters(k, x)
    end do
  end subroutine make_content

  subroutine put_letters(k, x)
    integer, intent(in) :: k
    integer(int64), intent(in) :: x
    character(len=16), parameter :: letters = 'etaoinshrdlucmf '
    integer :: i, n
    do i = 0, 15
      n = int(iand(ishft(x, -4*ieor(i, 1)), 15_int64)) + 1
      b(k + i) = letters(n:n)
    end do
  end subroutine put_letters

  subroutine turn(x)                   ! Marsaglia, Xorshift RNGs (2003)
    integer(int64), intent(inout) :: x
    x = ieor(x, ishft(x, 13))
    x = ieor(x, ishft(x, -7))
    x = ieor(x, ishft(x, 17))
  end subroutine turn

  subroutine write_more()
    integer :: n
    integer(int64) :: before, worst
    done = last
    worst = 0
    call system_clock(begin)
    before = begin
    do i = last + 1, last + count
      call make_content(i, n)
      call put_value(b(1:n), hash)
      place(1:32) = hash
      call put_number(place, 33, int(n, int64))
      call change_layers(addresses, b(1:address_length), hashed, place, is_done)
      if (.not. is_done) error stop 'too many addresses in one change'
      if (mod(i, int(batch, int64)) /= 0 .and. i < last + count) cycle
      call put_number(number, 1, i)
      call put_value(number, hash)
      call set_name(text, names_value, hash)
      call save_layers(addresses, map_hash, is_done)
      call set_name(pages, names_layers, map_hash)
      if (is_done) call commit(i, is_done)
      if (.not. is_done) error stop 'a change fails'
      call system_clock(ticks)
      worst = max(worst, ticks - before)
      before = ticks
      done = i
    end do
    call sum_up(done, is_done)
    if (.not. is_done) error stop 'the last start record fails'
    call system_clock(ticks)
    print '(a, f9.1, a, f9.1, a, f7.3)', 'written in s: ', real(ticks - begin, real64)/rate, '  us each: ', &
      1d6*real(ticks - begin, real64)/rate/count, '  longest change in s: ', real(worst, real64)/rate
  end subroutine write_more

  subroutine read_some(is_missing)     ! count of them at random by their addresses, or addresses that are not there
    logical, intent(in) :: is_missing
    integer :: n, kind, rest_length
    integer(int64) :: x
    x = 88172645463325252_int64 + count
    call system_clock(begin)
    do k = 1, int(count)
      call turn(x)
      i = 1 + mod(ishft(x, -1), max(1_int64, last))
      if (is_missing) i = i + 1000000000
      call make_content(i, n)
      call find_in_layers(addresses, b(1:address_length), kind, rest, rest_length, is_done)
      if (.not. is_done .or. (kind == hashed .eqv. is_missing)) error stop 'an address'
      if (is_missing) cycle
      hash = rest(1:32)
      call read_value(hash, 0_int64, c(1:n), is_done)
      if (.not. is_done) error stop 'a content cannot be read'
      if (.not. are_equal(b(1:n), c(1:n))) error stop 'a content has other bytes'
    end do
    call system_clock(ticks)
    print '(3a, f9.1)', trim(what), ', us each: ', '', 1d6*real(ticks - begin, real64)/rate/max(1_int64, count)
  end subroutine read_some

  subroutine read_once()               ! what stands in no bucket yet, or in pieces, counts as slow
    type(parcel) :: x(batch)
    type(parcel_opener) :: opener
    integer(int64) :: before, seconds
    integer :: round, slow
    logical :: is_open(batch), is_found(batch)
    slow = 0
    seconds = 0
    do i = 0, last/count - batch, batch
      do k = 1, batch
        call find_one((i + k)*count, x(k), is_found(k))
      end do
      call disk_use(before, stored)
      call system_clock(begin)
      is_open = .false.
      do round = 1, 3
        do k = 1, batch
          if (is_found(k) .and. .not. is_open(k)) call open_one((i + k)*count, x(k), opener, is_open(k))
        end do
        if (all(is_open)) exit
        call load_parcels(x, is_found .and. .not. is_open, .true., opener)
      end do
      call system_clock(ticks)
      seconds = seconds + ticks - begin
      slow = slow + sum(merge(0, 1, is_open))
      call disk_use(here, stored)
      if (here /= before) error stop 'what is read once stays in the file'
    end do
    print '(a, i0, a, f9.1, a, i0)', 'read once: ', i, '  per s: ', i*real(rate, real64)/max(1_int64, seconds), '  not read: ', slow
  end subroutine read_once

  subroutine find_one(number, x, is_found)           ! the lists that lead to it may come to the file
    integer(int64), intent(in) :: number
    type(parcel), intent(out) :: x
    logical, intent(out) :: is_found
    type(disk_parts) :: parts
    integer :: n, round
    call make_content(number, n)
    call get_hash(b(1:n), hash)
    do round = 1, 64
      call only_present(.true.)
      call find_parcel(hash, x, is_found)
      call only_present(.false.)
      call take_missing(parts)
      if (is_found .or. parts%count == 0) exit
      call fetch_parts(parts, is_done)
    end do
  end subroutine find_one

  subroutine open_one(number, x, opener, is_open)
    integer(int64), intent(in) :: number
    type(parcel), intent(inout) :: x
    type(parcel_opener), intent(inout) :: opener
    logical, intent(out) :: is_open
    integer :: n
    call make_content(number, n)
    call open_parcel(x, opener, c(1:n), is_open)
    if (is_open .and. .not. are_equal(b(1:n), c(1:n))) error stop 'a content has other bytes'
  end subroutine open_one

  subroutine read_in_threads()
    type(background_t) :: threads(batch)
    type(reader), target :: r(batch)
    integer(int64), allocatable :: all_ticks(:)
    integer(int64) :: t
    integer :: n, j
    call system_clock(begin)
    do n = 1, batch
      r(n)%seed = 88172645463325252_int64 + 7919*n
      allocate (r(n)%ticks(max(1_int64, count/batch)))
      call background_start(threads(n), read_alone, c_loc(r(n)))
    end do
    allocate (all_ticks(0))
    do n = 1, batch
      call background_wait(threads(n))
      all_ticks = [all_ticks, r(n)%ticks]
    end do
    call system_clock(ticks)
    do n = 2, size(all_ticks)
      t = all_ticks(n)
      do j = n - 1, 1, -1
        if (all_ticks(j) <= t) exit
        all_ticks(j + 1) = all_ticks(j)
      end do
      all_ticks(j + 1) = t
    end do
    n = size(all_ticks)
    print '(a, f9.1, 3(a, f9.3), a, f6.2)', 'reads per s: ', n*real(rate, real64)/(ticks - begin), '  ms median: ', &
      1d3*all_ticks((n + 1)/2)/rate, '  99 %: ', 1d3*all_ticks(max(1, n*99/100))/rate, '  longest: ', 1d3*all_ticks(n)/rate, &
      '  rounds each: ', real(sum(r%rounds), real64)/n
    print '(a, i0)', 'with the lock: ', sum(r%slow)
  end subroutine read_in_threads

  subroutine read_alone(context)
    type(c_ptr), intent(in) :: context
    type(reader), pointer :: r
    type(disk_parts) :: parts
    integer(int64) :: started, ended
    integer :: n, round
    logical :: is_read
    call c_f_pointer(context, r)
    do n = 1, size(r%ticks)
      call turn(r%seed)
      call system_clock(started)
      call read_freely(1 + mod(ishft(r%seed, -1), max(1_int64, last)), r%opener, is_read)
      if (.not. is_read) r%slow = r%slow + 1
      do round = 1, 65
        if (is_read) exit
        r%rounds = r%rounds + 1
        call lock_take(lock)
        call only_present(round < 65)
        call read_one(1 + mod(ishft(r%seed, -1), max(1_int64, last)), is_read)
        call only_present(.false.)
        call take_missing(parts)
        call lock_give(lock)
        if (is_read) cycle
        if (parts%count == 0) error stop 'a content cannot be read'
        call fetch_parts(parts, is_read)
        if (.not. is_read) error stop 'the bucket does not answer'
      end do
      call system_clock(ended)
      r%ticks(n) = ended - started
    end do
  end subroutine read_alone

  subroutine read_freely(number, opener, is_read)    ! with the lock only to find it. Not read: it is in the bucket
    integer(int64), intent(in) :: number
    type(parcel_opener), intent(inout) :: opener
    logical, intent(out) :: is_read
    type(parcel) :: x
    type(disk_parts) :: ignored
    character(len=1), allocatable :: right(:), found(:)
    integer :: n, kind, rest_length
    call lock_take(lock)
    call only_present(.true.)
    call make_content(number, n)
    right = b(1:n)
    call find_in_layers(addresses, right(1:address_length), kind, rest, rest_length, is_read)
    if (is_read .and. kind /= hashed) error stop 'an address is missing'
    if (is_read) call find_parcel(rest(1:32), x, is_read)
    call only_present(.false.)
    call take_missing(ignored)
    call lock_give(lock)
    if (.not. is_read) return
    allocate (found(n))
    call open_parcel(x, opener, found, is_read)
    if (.not. is_read) return
    if (any(found /= right)) error stop 'a content has other bytes'
  end subroutine read_freely

  subroutine read_one(number, is_read)
    integer(int64), intent(in) :: number
    logical, intent(out) :: is_read
    integer :: n, kind, rest_length
    call make_content(number, n)
    call find_in_layers(addresses, b(1:address_length), kind, rest, rest_length, is_read)
    if (.not. is_read) return
    if (kind /= hashed) error stop 'an address is missing'
    hash = rest(1:32)
    call read_value(hash, 0_int64, c(1:n), is_read)
    if (.not. is_read) return
    if (.not. are_equal(b(1:n), c(1:n))) error stop 'a content has other bytes'
  end subroutine read_one

  subroutine check_some()              ! count of them at random, and the last ones
    integer :: n, kind, rest_length
    integer(int64) :: x
    logical :: is_there
    x = begin
    call system_clock(begin)
    do k = 1, int(count)
      call turn(x)
      i = 1 + mod(ishft(x, -1), max(1_int64, last))
      if (k <= 2000) i = max(1_int64, last - k + 1)
      if (last == 0) exit
      call make_content(i, n)
      call get_hash(b(1:n), hash)
      if (value_size(hash) /= n) error stop 'a content is missing'
      call read_value(hash, 0_int64, c(1:n), is_done)
      if (.not. is_done) error stop 'a content cannot be read'
      if (.not. are_equal(b(1:n), c(1:n))) error stop 'a content has other bytes'
      call find_in_layers(addresses, b(1:address_length), kind, rest, rest_length, is_done)
      if (.not. is_done .or. kind /= hashed .or. rest_length /= 40) error stop 'an address is missing'
      if (.not. are_equal(rest(1:32), hash) .or. number_at(rest, 33) /= n) error stop 'an address leads to another content'
      hash(1) = achar(ieor(ichar(hash(1)), 1))
      is_there = has_value(hash)
      if (is_there) error stop 'a content is there that nobody wrote'
    end do
    call system_clock(ticks)
    print '(a, f9.1)', 'checked, us each: ', 1d6*real(ticks - begin, real64)/rate/max(1_int64, count)
  end subroutine check_some
end program stress
