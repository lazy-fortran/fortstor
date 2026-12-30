! The index: from the hash of a value to its place. New entries stand in memory. When it is full, they become a run on the disk,
! a sorted list in one or more files. The module merges joins runs. Of entries with the same hash the newest counts. See FORMAT.md.
module sorted_runs
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part
  use index_files, only: read_index_block, index_block, index_first
  implicit none
  private
  public :: index_table, make_index_table, change_memory, double_memory, clear_index_table, add_entry, find_entry, is_index_full, &
            save_index_table, load_index_table, saved_size, entry_count, file_size, entry_size, index_places
  ! For merges
  public :: is_less, run_entries, blocks_of, words_of, first_entry, entry_place, head_place, most_entries, forget_memory, &
            run_at, append_file, new_file, drop_first_file, &
            take_head, read_head, filter_word, filter_bits, first_block, entries_in, read_entries, entries_before, level_limit, &
            width, runs_in_level

  integer, parameter :: entry_size = 40
  integer, parameter :: in_others = index_block/entry_size, in_first = index_first/entry_size         ! entries in a block
  integer, parameter :: level_limit = 12, width = 4, runs_in_level = 2*width + 1
  integer(int64), parameter :: top = ishft(1_int64, 63)

  type :: index_file
    integer(int64) :: address
    character(len=1) :: hash(32)
    integer :: entries, level
    integer(int64) :: last(3)          ! hash of the last entry
    integer :: fences                  ! place in fence behind which its own ones begin, -1: not read yet
    integer :: slot                    ! of its filter, 0: none
    integer :: next                    ! free one
    logical :: is_new                  ! written since the last forget_new_files
  end type index_file

  type :: run
    integer :: first, count            ! its files in order
  end type run

  type :: index_table
    integer :: blocks_in_file, memory_limit, file_limit, filter_words, filter_slots
    ! In memory
    integer(int64), allocatable :: h(:)                          ! 3 for each entry
    integer(int64), allocatable :: value(:)                      ! 2 for each entry
    integer, allocatable :: chain(:), slot(:), order(:), other(:)
    integer :: count
    ! On the disk
    type(index_file), allocatable :: f(:)
    integer :: free_file
    integer, allocatable :: list(:)    ! files of all runs, each run without a gap
    integer :: list_end
    type(run) :: r(108)                ! runs_in_level for each level, the oldest first. The last one of a level is being made
    integer :: runs(level_limit)       ! complete ones
    logical :: is_merging(level_limit)
    integer(int64) :: bound(36)        ! 3 for each level: up to here the entries stand in the new run
    integer(int64) :: credit(level_limit)
    ! What is read
    integer(int64), allocatable :: fence(:)                      ! first part of the first hash in each block
    integer(int64), allocatable :: filter(:)                     ! filter_words for each slot
    integer, allocatable :: owner(:)                             ! file of the slot, 0: free
    character(len=1), allocatable :: block(:)                    ! one for each source of a merge, and one for searching
    character(len=1), allocatable :: content(:)                  ! file that is written
    integer(int64) :: new_last(3)
    integer(int64) :: reads            ! blocks read, to be looked at by tests
  end type index_table

contains

  ! ------ Hashes: three numbers, compared without a sign

  pure function is_less(a1, a2, a3, b1, b2, b3) result(r)
    integer(int64), intent(in) :: a1, a2, a3, b1, b2, b3
    logical :: r
    r = ieor(a1, top) < ieor(b1, top)
    if (a1 /= b1) return
    r = ieor(a2, top) < ieor(b2, top)
    if (a2 /= b2) return
    r = ieor(a3, top) < ieor(b3, top)
  end function is_less

  ! ------ Places in a file: the entries, then the fences and the filter

  function blocks_of(entries) result(r)
    integer, intent(in) :: entries
    integer :: r
    r = 1
    if (entries > in_first) r = 2 + (entries - in_first - 1)/in_others
  end function blocks_of

  function first_entry(b) result(r)    ! of a block, both from 0
    integer, intent(in) :: b
    integer :: r
    r = 0
    if (b > 0) r = in_first + (b - 1)*in_others
  end function first_entry

  function words_of(entries) result(r)               ! of the filter: 8 bits for each entry
    integer, intent(in) :: entries
    integer :: r
    r = (entries + 7)/8
  end function words_of

  function entry_place(n) result(r)    ! of entry n from 0. A block may have a little room behind its entries
    integer, intent(in) :: n
    integer :: r
    r = n*entry_size
    if (n >= in_first) r = index_first + (n - in_first)/in_others*index_block + mod(n - in_first, in_others)*entry_size
  end function entry_place

  function head_place(entries) result(r)             ! of fences and filter
    integer, intent(in) :: entries
    integer :: r
    r = entry_place(entries - 1) + entry_size
  end function head_place

  function file_size(entries) result(r)
    integer, intent(in) :: entries
    integer :: r
    r = head_place(entries) + 8*(blocks_of(entries) + words_of(entries))
  end function file_size

  function most_entries(t) result(r)                 ! in a file
    type(index_table), intent(in) :: t
    integer :: r
    r = first_entry(t%blocks_in_file)
  end function most_entries

  ! ------ Beginning

  subroutine make_index_table(t, memory_limit, blocks_in_file, file_limit, filter_slots)
    type(index_table), intent(inout) :: t
    integer, intent(in) :: memory_limit              ! entries
    integer, intent(in) :: blocks_in_file, file_limit, filter_slots
    t%blocks_in_file = blocks_in_file
    t%file_limit = file_limit
    t%filter_slots = filter_slots
    t%filter_words = words_of(most_entries(t))
    allocate (t%f(file_limit), t%list(2*file_limit + 64), t%fence(file_limit*blocks_in_file))
    allocate (t%filter(filter_slots*t%filter_words), t%owner(filter_slots))
    allocate (t%block((width + 1)*index_block))
    allocate (t%content(file_size(most_entries(t))))
    call change_memory(t, memory_limit)
    call clear_index_table(t)
  end subroutine make_index_table

  subroutine change_memory(t, memory_limit)          ! what stood there is lost
    type(index_table), intent(inout) :: t
    integer, intent(in) :: memory_limit
    integer :: slots
    if (allocated(t%h)) deallocate (t%h, t%value, t%chain, t%slot, t%order, t%other)
    t%memory_limit = memory_limit
    slots = 1
    do while (slots < memory_limit)
      slots = 2*slots
    end do
    allocate (t%h(3*memory_limit), t%value(2*memory_limit), t%chain(memory_limit), t%slot(slots))
    allocate (t%order(memory_limit), t%other(memory_limit))
  end subroutine change_memory

  subroutine clear_index_table(t)
    type(index_table), intent(inout) :: t
    integer :: i
    call forget_memory(t)
    do i = 1, t%file_limit
      t%f(i)%next = i + 1
    end do
    t%f(t%file_limit)%next = 0
    t%free_file = 1
    t%list_end = 0
    t%reads = 0
    do i = 1, size(t%r)
      t%r(i)%first = 1
      t%r(i)%count = 0
    end do
    do i = 1, level_limit
      t%runs(i) = 0
      t%is_merging(i) = .false.
      t%credit(i) = 0
    end do
    do i = 1, t%filter_slots
      t%owner(i) = 0
    end do
  end subroutine clear_index_table

  subroutine forget_memory(t)
    type(index_table), intent(inout) :: t
    integer :: i
    t%count = 0
    do i = 1, size(t%slot)
      t%slot(i) = 0
    end do
  end subroutine forget_memory

  function run_entries(t, n) result(r)
    type(index_table), intent(in) :: t
    integer, intent(in) :: n
    integer(int64) :: r
    integer :: j
    r = 0
    do j = t%r(n)%first, t%r(n)%first + t%r(n)%count - 1
      r = r + t%f(t%list(j))%entries
    end do
  end function run_entries

  function entry_count(t) result(r)    ! also older ones that a newer one replaces
    type(index_table), intent(in) :: t
    integer(int64) :: r
    integer :: i
    r = t%count
    do i = 1, size(t%r)
      r = r + run_entries(t, i)
    end do
  end function entry_count

  subroutine index_places(t, address, count)         ! addresses of all files, behind the first count ones that stand there already
    type(index_table), intent(in) :: t
    integer(int64), intent(inout) :: address(:)
    integer, intent(inout) :: count
    integer :: i, j
    do i = 1, size(t%r)
      do j = t%r(i)%first, t%r(i)%first + t%r(i)%count - 1
        count = count + 1
        address(count) = t%f(t%list(j))%address
      end do
    end do
  end subroutine index_places

  ! ------ Entries in memory

  function memory_slot(t, h1) result(r)
    type(index_table), intent(in) :: t
    integer(int64), intent(in) :: h1
    integer :: r
    r = int(iand(h1, int(size(t%slot) - 1, int64))) + 1
  end function memory_slot

  function place_in_memory(t, h1, h2, h3) result(r)  ! 0: it is not there
    type(index_table), intent(in) :: t
    integer(int64), intent(in) :: h1, h2, h3
    integer :: r
    r = t%slot(memory_slot(t, h1))
    do while (r > 0)
      if (t%h(3*r - 2) == h1 .and. t%h(3*r - 1) == h2 .and. t%h(3*r) == h3) return
      r = t%chain(r)
    end do
  end function place_in_memory

  function is_index_full(t) result(r)  ! flush_entries has to come before the next entry
    type(index_table), intent(in) :: t
    logical :: r
    r = t%count == t%memory_limit
  end function is_index_full

  subroutine add_entry(t, h1, h2, h3, a, b)          ! a and b are its value. a = 0: it is gone
    type(index_table), intent(inout) :: t
    integer(int64), intent(in) :: h1, h2, h3, a, b
    integer :: n, s
    n = place_in_memory(t, h1, h2, h3)
    if (n == 0) then
      t%count = t%count + 1
      n = t%count
      t%h(3*n - 2) = h1
      t%h(3*n - 1) = h2
      t%h(3*n) = h3
      s = memory_slot(t, h1)
      t%chain(n) = t%slot(s)
      t%slot(s) = n
    end if
    t%value(2*n - 1) = a
    t%value(2*n) = b
  end subroutine add_entry

  subroutine double_memory(t)          ! for whoever must not write
    type(index_table), intent(inout) :: t
    integer(int64), allocatable :: h(:), value(:)
    integer :: i, count
    count = t%count
    allocate (h(3*count), value(2*count))
    do i = 1, 3*count
      h(i) = t%h(i)
    end do
    do i = 1, 2*count
      value(i) = t%value(i)
    end do
    call change_memory(t, 2*t%memory_limit)
    call forget_memory(t)
    do i = 1, count
      call add_entry(t, h(3*i - 2), h(3*i - 1), h(3*i), value(2*i - 1), value(2*i))
    end do
  end subroutine double_memory

  ! ------ Files of a run

  function run_at(level, i) result(r)
    integer, intent(in) :: level, i
    integer :: r
    r = (level - 1)*runs_in_level + i
  end function run_at

  subroutine close_list_gaps(t)
    type(index_table), intent(inout) :: t
    integer :: i, j, next, at, best
    at = 0
    next = 0
    do                                 ! the runs in the order in which they lie there
      best = 0
      do i = 1, size(t%r)
        if (t%r(i)%count == 0 .or. t%r(i)%first <= next) cycle
        if (best > 0) then
          if (t%r(i)%first > t%r(best)%first) cycle
        end if
        best = i
      end do
      if (best == 0) exit
      next = t%r(best)%first
      do j = 0, t%r(best)%count - 1
        t%list(at + 1 + j) = t%list(next + j)
      end do
      t%r(best)%first = at + 1
      next = max(next, at + t%r(best)%count)         ! later runs begin behind it
      at = at + t%r(best)%count
    end do
    t%list_end = at
  end subroutine close_list_gaps

  subroutine append_file(t, n, file)
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n, file
    integer :: i, first
    if (t%list_end + t%r(n)%count + 1 > size(t%list)) call close_list_gaps(t)
    if (t%r(n)%count == 0 .or. t%r(n)%first + t%r(n)%count /= t%list_end + 1) then
      first = t%list_end + 1
      do i = 0, t%r(n)%count - 1
        t%list(first + i) = t%list(t%r(n)%first + i)
      end do
      t%r(n)%first = first
    end if
    t%r(n)%count = t%r(n)%count + 1
    t%list_end = t%r(n)%first + t%r(n)%count - 1
    t%list(t%list_end) = file
  end subroutine append_file

  subroutine new_file(t, n)            ! 0: there are too many
    type(index_table), intent(inout) :: t
    integer, intent(out) :: n
    n = t%free_file
    if (n == 0) return
    t%free_file = t%f(n)%next
    t%f(n)%slot = 0
    t%f(n)%fences = -1
    t%f(n)%is_new = .false.
  end subroutine new_file

  subroutine drop_first_file(t, n)     ! of run n
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    integer :: file
    file = t%list(t%r(n)%first)
    if (t%f(file)%slot > 0) t%owner(t%f(file)%slot) = 0
    t%f(file)%next = t%free_file
    t%free_file = file
    t%r(n)%first = t%r(n)%first + 1
    t%r(n)%count = t%r(n)%count - 1
  end subroutine drop_first_file

  ! ------ Fences and filters

  subroutine take_filter_slot(t, n)    ! a file of a lower level gets one first, as its filter saves as much for less memory
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    integer :: i, best
    best = 0
    do i = 1, t%filter_slots
      if (t%owner(i) == 0) then
        best = i
        exit
      end if
      if (t%f(t%owner(i))%level <= t%f(n)%level) cycle
      if (best > 0) then
        if (t%f(t%owner(i))%level <= t%f(t%owner(best))%level) cycle
      end if
      best = i
    end do
    if (best == 0) return
    if (t%owner(best) > 0) t%f(t%owner(best))%slot = 0
    t%owner(best) = n
    t%f(n)%slot = best
  end subroutine take_filter_slot

  subroutine take_head(t, n, head, at)               ! fences and filter of file n, which stand in head behind at
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n, at
    character(len=1), intent(in) :: head(:)
    integer :: i, to
    t%f(n)%fences = (n - 1)*t%blocks_in_file
    do i = 1, blocks_of(t%f(n)%entries)
      t%fence(t%f(n)%fences + i) = number_at(head, at + 8*i - 7)
    end do
    call take_filter_slot(t, n)
    if (t%f(n)%slot == 0) return
    to = (t%f(n)%slot - 1)*t%filter_words
    do i = 1, words_of(t%f(n)%entries)
      t%filter(to + i) = number_at(head, at + 8*(blocks_of(t%f(n)%entries) + i) - 7)
    end do
  end subroutine take_head

  subroutine read_head(t, n, is_done)  ! uses content
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    integer :: b, at, bytes, first
    is_done = t%f(n)%fences >= 0
    if (is_done) return
    first = head_place(t%f(n)%entries)               ! bytes of the file before first are not needed
    at = 0
    b = 0
    do while (at < file_size(t%f(n)%entries))
      bytes = index_block
      if (b == 0) bytes = index_first
      bytes = min(bytes, file_size(t%f(n)%entries) - at)
      if (at + bytes > first) then
        call read_index_block(t%f(n)%address, file_size(t%f(n)%entries), b, file_size(t%f(n)%entries), &
                              t%content(at + 1:at + bytes), is_done)
        if (.not. is_done) return
        t%reads = t%reads + 1
      end if
      at = at + bytes
      b = b + 1
    end do
    is_done = .true.
    call take_head(t, n, t%content, first)
  end subroutine read_head

  function filter_word(h2, words) result(r)
    integer(int64), intent(in) :: h2
    integer, intent(in) :: words
    integer :: r
    r = int(mod(ishft(h2, -1), int(words, int64))) + 1
  end function filter_word

  function filter_bits(h3) result(r)   ! 4 of 64
    integer(int64), intent(in) :: h3
    integer(int64) :: r
    integer :: i
    r = 0
    do i = 0, 3
      r = ior(r, ishft(1_int64, int(iand(ishft(h3, -6*i), 63_int64))))
    end do
  end function filter_bits

  function may_contain(t, n, h2, h3) result(r)
    type(index_table), intent(in) :: t
    integer, intent(in) :: n
    integer(int64), intent(in) :: h2, h3
    logical :: r
    integer(int64) :: bits
    r = t%f(n)%slot == 0
    if (r) return
    bits = filter_bits(h3)
    r = iand(t%filter((t%f(n)%slot - 1)*t%filter_words + filter_word(h2, words_of(t%f(n)%entries))), bits) == bits
  end function may_contain

  ! ------ Searching

  function first_block(t, n, h1) result(r)           ! of file n that can have an entry with h1, from 1
    type(index_table), intent(in) :: t
    integer, intent(in) :: n
    integer(int64), intent(in) :: h1
    integer :: r, low, high, middle
    low = 1
    high = blocks_of(t%f(n)%entries) + 1
    do while (high - low > 1)
      middle = (low + high)/2
      if (ieor(t%fence(t%f(n)%fences + middle), top) < ieor(h1, top)) then
        low = middle
      else
        high = middle
      end if
    end do
    r = low
  end function first_block

  function entries_in(t, n, b) result(r)
    type(index_table), intent(in) :: t
    integer, intent(in) :: n, b
    integer :: r
    r = min(first_entry(b), t%f(n)%entries) - first_entry(b - 1)
  end function entries_in

  subroutine read_entries(t, n, b, place, is_done)   ! block b of the entries of file n
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n, b, place
    logical, intent(out) :: is_done
    integer :: at
    at = (place - 1)*index_block
    call read_index_block(t%f(n)%address, file_size(t%f(n)%entries), b - 1, 0, &
                          t%block(at + 1:at + entries_in(t, n, b)*entry_size), is_done)
    t%reads = t%reads + 1
  end subroutine read_entries

  ! Number of the entries in a block that stand before the hash
  function entries_before(block, at, count, h1, h2, h3) result(low)
    character(len=1), intent(in) :: block(:)
    integer, intent(in) :: at, count
    integer(int64), intent(in) :: h1, h2, h3
    integer :: low, high, middle, e
    low = 0
    high = count
    do while (low < high)
      middle = (low + high)/2
      e = at + middle*entry_size
      if (is_less(number_at(block, e + 1), number_at(block, e + 9), number_at(block, e + 17), h1, h2, h3)) then
        low = middle + 1
      else
        high = middle
      end if
    end do
  end function entries_before

  function file_with(t, n, h1, h2, h3) result(low)   ! first file of run n that does not end before the hash, from 0
    type(index_table), intent(in) :: t
    integer, intent(in) :: n
    integer(int64), intent(in) :: h1, h2, h3
    integer :: low, high, middle, file
    low = 0
    high = t%r(n)%count
    do while (low < high)
      middle = (low + high)/2
      file = t%list(t%r(n)%first + middle)
      if (is_less(t%f(file)%last(1), t%f(file)%last(2), t%f(file)%last(3), h1, h2, h3)) then
        low = middle + 1
      else
        high = middle
      end if
    end do
  end function file_with

  subroutine find_in_run(t, n, h1, h2, h3, a, b, is_there, is_done)
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    integer(int64), intent(in) :: h1, h2, h3
    integer(int64), intent(inout) :: a, b
    logical, intent(out) :: is_there, is_done
    integer :: k, file, place, at, e
    is_there = .false.
    is_done = .true.
    k = file_with(t, n, h1, h2, h3)
    if (k == t%r(n)%count) return
    file = t%list(t%r(n)%first + k)
    call read_head(t, file, is_done)
    if (.not. is_done) return
    if (.not. may_contain(t, file, h2, h3)) return
    at = width*index_block
    do k = first_block(t, file, h1), blocks_of(t%f(file)%entries)
      if (ieor(t%fence(t%f(file)%fences + k), top) > ieor(h1, top)) return
      call read_entries(t, file, k, width + 1, is_done)
      if (.not. is_done) return
      place = entries_before(t%block, at, entries_in(t, file, k), h1, h2, h3)
      if (place == entries_in(t, file, k)) cycle     ! several blocks may begin with the same first part
      e = at + place*entry_size
      is_there = number_at(t%block, e + 1) == h1 .and. number_at(t%block, e + 9) == h2 .and. number_at(t%block, e + 17) == h3
      if (is_there) a = number_at(t%block, e + 25)
      if (is_there) b = number_at(t%block, e + 33)
      return
    end do
  end subroutine find_in_run

  subroutine find_entry(t, h1, h2, h3, a, b, is_done)            ! a = 0: there is none. is_done is false if a file is damaged
    type(index_table), intent(inout) :: t
    integer(int64), intent(in) :: h1, h2, h3
    integer(int64), intent(out) :: a, b
    logical, intent(out) :: is_done
    integer :: level, i, n
    logical :: is_there, is_moved
    a = 0
    b = 0
    is_done = .true.
    n = place_in_memory(t, h1, h2, h3)
    if (n > 0) a = t%value(2*n - 1)
    if (n > 0) b = t%value(2*n)
    if (n > 0) return
    do level = 1, level_limit
      do i = t%runs(level), 1, -1
        n = run_at(level, i)
        if (t%is_merging(level) .and. i <= width) then           ! the entries up to the bound are in the new run
          is_moved = .not. is_less(t%bound(3*level - 2), t%bound(3*level - 1), t%bound(3*level), h1, h2, h3)
          if (is_moved .and. i < width) exit
          if (is_moved) n = run_at(level, runs_in_level)
        end if
        call find_in_run(t, n, h1, h2, h3, a, b, is_there, is_done)
        if (is_there .or. .not. is_done) return
      end do
    end do
  end subroutine find_entry

  ! ------ The list of all runs, for the start record. The entries in memory are not in it

  function saved_size(t) result(r)
    type(index_table), intent(in) :: t
    integer :: r, i
    r = 48*level_limit + 8*size(t%r)
    do i = 1, size(t%r)
      r = r + 72*t%r(i)%count
    end do
  end function saved_size

  subroutine save_index_table(t, b)    ! saved_size bytes
    type(index_table), intent(in) :: t
    character(len=1), intent(inout) :: b(:)
    integer :: i, j, k, at, file
    integer(int64) :: merging
    at = 0
    do i = 1, level_limit
      merging = 0
      if (t%is_merging(i)) merging = 1
      call put_number(b, at + 1, int(t%runs(i), int64))
      call put_number(b, at + 9, merging)
      call put_number(b, at + 17, t%credit(i))
      do j = 1, 3
        if (merging == 1) call put_number(b, at + 17 + 8*j, t%bound(3*i - 3 + j))
        if (merging == 0) call put_number(b, at + 17 + 8*j, 0_int64)
      end do
      at = at + 48
    end do
    do i = 1, size(t%r)
      call put_number(b, at + 1, int(t%r(i)%count, int64))
      at = at + 8
      do j = t%r(i)%first, t%r(i)%first + t%r(i)%count - 1
        file = t%list(j)
        call copy_part(t%f(file)%hash, 1, b, at + 1, 32)
        call put_number(b, at + 33, t%f(file)%address)
        call put_number(b, at + 41, int(t%f(file)%entries, int64))
        do k = 1, 3
          call put_number(b, at + 41 + 8*k, t%f(file)%last(k))
        end do
        at = at + 72
      end do
    end do
  end subroutine save_index_table

  subroutine load_index_table(t, b, is_done)         ! is_done is false if the list cannot be right
    type(index_table), intent(inout) :: t
    character(len=1), intent(in) :: b(:)
    logical, intent(out) :: is_done
    integer :: i, j, k, at, file
    integer(int64) :: count
    call clear_index_table(t)
    is_done = size(b) >= 48*level_limit + 8*size(t%r)
    if (.not. is_done) return
    at = 0
    do i = 1, level_limit
      is_done = is_done .and. number_at(b, at + 1) >= 0 .and. number_at(b, at + 1) <= 2*width
      if (.not. is_done) return
      t%runs(i) = int(number_at(b, at + 1))
      t%is_merging(i) = number_at(b, at + 9) == 1
      is_done = .not. t%is_merging(i) .or. (t%runs(i) >= width .and. i < level_limit)
      if (.not. is_done) return
      t%credit(i) = number_at(b, at + 17)
      do j = 1, 3
        t%bound(3*i - 3 + j) = number_at(b, at + 17 + 8*j)
      end do
      at = at + 48
    end do
    do i = 1, size(t%r)
      is_done = at + 8 <= size(b)
      if (.not. is_done) return
      count = number_at(b, at + 1)
      at = at + 8
      is_done = count >= 0 .and. count <= (size(b) - at)/72
      if (.not. is_done) return
      do j = 1, int(count)
        call new_file(t, file)
        is_done = file > 0 .and. number_at(b, at + 41) >= 1 .and. number_at(b, at + 41) <= most_entries(t)
        if (.not. is_done) return
        call copy_part(b, at + 1, t%f(file)%hash, 1, 32)
        t%f(file)%address = number_at(b, at + 33)
        t%f(file)%entries = int(number_at(b, at + 41))
        t%f(file)%level = (i - 1)/runs_in_level + 1
        do k = 1, 3
          t%f(file)%last(k) = number_at(b, at + 41 + 8*k)
        end do
        call append_file(t, i, file)
        at = at + 72
      end do
    end do
    is_done = at == size(b)
  end subroutine load_index_table
end module sorted_runs
