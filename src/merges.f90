! Writing the index. Four runs of a level are merged into one of the next level, file by file in the order of the hashes, so that no
! step takes long and an entry is written once for each level. After an error the table is to be loaded again.
module merges
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part
  use index_files, only: write_index_file, read_index_block, index_block, index_first
  use sorted_runs, only: index_table, entry_size, file_size, is_less, run_entries, words_of, blocks_of, first_entry, entry_place, &
                         head_place, most_entries, level_limit, forget_memory, run_at, append_file, new_file, drop_first_file, &
                         take_head, read_head, filter_word, filter_bits, first_block, entries_in, read_entries, entries_before, &
                         width, runs_in_level
  implicit none
  private
  public :: flush_entries, merge_some, move_index_files, check_new_files, forget_new_files

  integer(int64), parameter :: small_run = 1024      ! times 4 for each level: such a run stays

contains

  ! ------ Writing

  subroutine put_new_entry(t, n, h1, h2, h3, a, b)   ! as number n of the new file
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    integer(int64), intent(in) :: h1, h2, h3, a, b
    integer :: at
    at = entry_place(n - 1)
    call put_number(t%content, at + 1, h1)
    call put_number(t%content, at + 9, h2)
    call put_number(t%content, at + 17, h3)
    call put_number(t%content, at + 25, a)
    call put_number(t%content, at + 33, b)
    t%new_last(1) = h1
    t%new_last(2) = h2
    t%new_last(3) = h3
  end subroutine put_new_entry

  subroutine write_file(t, count, n, level, is_done) ! with the new entries. It becomes the last one of run n
    type(index_table), intent(inout) :: t
    integer, intent(in) :: count, n, level
    logical, intent(out) :: is_done
    integer :: file, head, i, at, b, blocks, words
    blocks = blocks_of(count)
    words = words_of(count)
    head = head_place(count)
    do b = 1, blocks - 1               ! what is left at the end of a block
      do i = entry_place(first_entry(b) - 1) + entry_size + 1, entry_place(first_entry(b))
        t%content(i) = achar(0)
      end do
    end do
    do i = head + 1, file_size(count)
      t%content(i) = achar(0)
    end do
    do i = 1, blocks
      call copy_part(t%content, entry_place(first_entry(i - 1)) + 1, t%content, head + 8*i - 7, 8)
    end do
    do i = 1, count
      at = entry_place(i - 1)
      call add_bits(t%content, head + 8*(blocks + filter_word(number_at(t%content, at + 9), words)) - 7, &
                    filter_bits(number_at(t%content, at + 17)))
    end do
    call new_file(t, file)
    is_done = file > 0
    if (.not. is_done) return
    t%f(file)%entries = count
    t%f(file)%level = level
    t%f(file)%is_new = .true.
    do i = 1, 3
      t%f(file)%last(i) = t%new_last(i)
    end do
    call write_index_file(t%content(1:file_size(count)), t%f(file)%address, t%f(file)%hash, is_done)
    if (.not. is_done) return
    call take_head(t, file, t%content, head)
    call append_file(t, n, file)
  end subroutine write_file

  subroutine add_bits(b, at, bits)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at
    integer(int64), intent(in) :: bits
    call put_number(b, at, ior(number_at(b, at), bits))
  end subroutine add_bits

  subroutine sort_memory(t)            ! runs of growing length are joined
    type(index_table), intent(inout) :: t
    integer :: length, first, i, j, k, middle, last, a, b
    logical :: takes_i
    do i = 1, t%count
      t%order(i) = i
    end do
    length = 1
    do while (length < t%count)
      first = 1
      do while (first <= t%count)
        i = first
        middle = min(t%count, first + length - 1)
        last = min(t%count, first + 2*length - 1)
        j = middle + 1
        do k = first, last
          takes_i = j > last
          if (.not. takes_i .and. i <= middle) then
            a = 3*t%order(i)
            b = 3*t%order(j)
            takes_i = is_less(t%h(a - 2), t%h(a - 1), t%h(a), t%h(b - 2), t%h(b - 1), t%h(b))
          end if
          if (takes_i) then
            t%other(k) = t%order(i)
            i = i + 1
          else
            t%other(k) = t%order(j)
            j = j + 1
          end if
        end do
        first = last + 1
      end do
      do k = 1, t%count
        t%order(k) = t%other(k)
      end do
      length = 2*length
    end do
  end subroutine sort_memory

  subroutine flush_entries(t, is_done)               ! memory becomes a run, and the merges go on by as much
    type(index_table), intent(inout) :: t
    logical, intent(out) :: is_done
    integer :: i, n, e, level
    is_done = .true.
    if (t%count == 0) return
    if (t%runs(1) == 2*width) call finish_merge(t, 1, is_done)
    if (.not. is_done) return
    call sort_memory(t)
    n = 0
    do i = 1, t%count
      e = t%order(i)
      n = n + 1
      call put_new_entry(t, n, t%h(3*e - 2), t%h(3*e - 1), t%h(3*e), t%value(2*e - 1), t%value(2*e))
      if (n < most_entries(t) .and. i < t%count) cycle
      call write_file(t, n, run_at(1, t%runs(1) + 1), 1, is_done)
      if (.not. is_done) return
      n = 0
    end do
    t%runs(1) = t%runs(1) + 1
    do level = 1, level_limit
      if (t%is_merging(level) .or. t%runs(level) >= width) t%credit(level) = t%credit(level) + t%count
    end do
    call forget_memory(t)
    call merge_some(t, is_done)
  end subroutine flush_entries

  ! ------ Merging

  subroutine merge_some(t, is_done)    ! as much as the new entries require
    type(index_table), intent(inout) :: t
    logical, intent(out) :: is_done
    integer :: level
    is_done = .true.
    do level = 1, level_limit
      do while (is_done .and. (t%is_merging(level) .or. t%runs(level) >= width) .and. t%credit(level) > 0)
        call merge_step(t, level, is_done)
      end do
      if (.not. is_done) return
    end do
  end subroutine merge_some

  recursive subroutine finish_merge(t, level, is_done)
    type(index_table), intent(inout) :: t
    integer, intent(in) :: level
    logical, intent(out) :: is_done
    integer :: before
    is_done = .true.
    before = t%runs(level)
    do while (is_done .and. t%runs(level) == before)
      call merge_step(t, level, is_done)
    end do
  end subroutine finish_merge

  function is_oldest(t, level) result(r)             ! nothing stands behind this level, so removed entries can go
    type(index_table), intent(in) :: t
    integer, intent(in) :: level
    logical :: r
    integer :: i
    r = .true.
    do i = level + 1, level_limit
      r = r .and. t%runs(i) == 0
    end do
  end function is_oldest

  subroutine load_source(t, n, place, file, b, at, h, is_done)   ! the entry at in block b of the file, or of what follows
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n, place
    integer, intent(inout) :: file(:), b(:), at(:)   ! file counts from 0 in run n. At its end it is the number of files
    integer(int64), intent(inout) :: h(:)
    logical, intent(out) :: is_done
    integer :: f, e, i
    is_done = .true.
    f = t%list(t%r(n)%first + file(place))
    if (at(place) == entries_in(t, f, b(place))) then
      at(place) = 0
      b(place) = b(place) + 1
      if (b(place) > blocks_of(t%f(f)%entries)) then
        b(place) = 1
        file(place) = file(place) + 1
        if (file(place) == t%r(n)%count) return
        f = t%list(t%r(n)%first + file(place))
      end if
      call read_entries(t, f, b(place), place, is_done)
      if (.not. is_done) return
    end if
    e = (place - 1)*index_block + at(place)*entry_size
    do i = 1, 3
      h(3*place - 3 + i) = number_at(t%block, e + 8*i - 7)
    end do
  end subroutine load_source

  subroutine open_source(t, n, place, level, file, b, at, h, is_done)  ! at the first entry behind the bound
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n, place, level
    integer, intent(inout) :: file(:), b(:), at(:)
    integer(int64), intent(inout) :: h(:)
    logical, intent(out) :: is_done
    integer :: f, e
    integer(int64) :: h1, h2, h3
    file(place) = 0
    b(place) = 1
    at(place) = 0
    is_done = .true.
    if (t%r(n)%count == 0) return
    f = t%list(t%r(n)%first)
    if (.not. t%is_merging(level)) then
      call read_entries(t, f, 1, place, is_done)
    else
      h1 = t%bound(3*level - 2)
      h2 = t%bound(3*level - 1)
      h3 = t%bound(3*level)
      call read_head(t, f, is_done)
      if (.not. is_done) return
      b(place) = first_block(t, f, h1)
      do
        call read_entries(t, f, b(place), place, is_done)
        if (.not. is_done) return
        e = (place - 1)*index_block
        at(place) = entries_before(t%block, e, entries_in(t, f, b(place)), h1, h2, h3)
        if (at(place) < entries_in(t, f, b(place))) exit
        if (b(place) == blocks_of(t%f(f)%entries)) exit
        b(place) = b(place) + 1
      end do
      e = e + at(place)*entry_size
      if (at(place) < entries_in(t, f, b(place))) then
        if (number_at(t%block, e + 1) == h1 .and. number_at(t%block, e + 9) == h2 .and. number_at(t%block, e + 17) == h3) &
          at(place) = at(place) + 1
      end if
    end if
    if (is_done) call load_source(t, n, place, file, b, at, h, is_done)
  end subroutine open_source

  recursive subroutine merge_step(t, level, is_done)           ! writes one file of the new run
    type(index_table), intent(inout) :: t
    integer, intent(in) :: level
    logical, intent(out) :: is_done
    integer :: file(width), b(width), at(width), i, n, best, new, e
    integer(int64) :: h(3*width), h1, h2, h3
    logical :: forgets
    new = run_at(level, runs_in_level)
    if (.not. t%is_merging(level)) t%r(new)%count = 0
    do i = 1, width
      call open_source(t, run_at(level, i), i, level, file, b, at, h, is_done)
      if (.not. is_done) return
    end do
    forgets = is_oldest(t, level)
    n = 0
    best = 1
    h1 = 0
    h2 = 0
    h3 = 0
    do while (n < most_entries(t))
      best = 0
      do i = width, 1, -1              ! of equal ones the newest
        if (file(i) == t%r(run_at(level, i))%count) cycle
        if (best > 0) then
          if (.not. is_less(h(3*i - 2), h(3*i - 1), h(3*i), h(3*best - 2), h(3*best - 1), h(3*best))) cycle
        end if
        best = i
      end do
      if (best == 0) exit
      h1 = h(3*best - 2)
      h2 = h(3*best - 1)
      h3 = h(3*best)
      e = (best - 1)*index_block + at(best)*entry_size
      if (.not. forgets .or. number_at(t%block, e + 25) /= 0) then
        call copy_part(t%block, e + 1, t%content, entry_place(n) + 1, entry_size)
        n = n + 1
      end if
      do i = 1, width
        if (file(i) == t%r(run_at(level, i))%count) cycle
        if (h(3*i - 2) /= h1 .or. h(3*i - 1) /= h2 .or. h(3*i) /= h3) cycle
        at(i) = at(i) + 1
        t%credit(level) = t%credit(level) - 1
        call load_source(t, run_at(level, i), i, file, b, at, h, is_done)
        if (.not. is_done) return
      end do
    end do
    if (n > 0) then
      do i = 1, 3
        t%new_last(i) = number_at(t%content, entry_place(n - 1) + 8*i - 7)
      end do
      call write_file(t, n, new, level + 1, is_done)
      if (.not. is_done) return
    end if
    if (best == 0) call end_merge(t, level, is_done)
    if (best == 0) return
    t%is_merging(level) = .true.
    t%bound(3*level - 2) = h1
    t%bound(3*level - 1) = h2
    t%bound(3*level) = h3
    do i = 1, width
      n = run_at(level, i)
      do while (t%r(n)%count > 0)
        e = t%list(t%r(n)%first)
        if (is_less(h1, h2, h3, t%f(e)%last(1), t%f(e)%last(2), t%f(e)%last(3))) exit
        call drop_first_file(t, n)
      end do
    end do
  end subroutine merge_step

  ! The new run becomes the newest of the next level. A small one stays as the oldest of its own, so that many small ones need no
  ! levels
  recursive subroutine end_merge(t, level, is_done)
    type(index_table), intent(inout) :: t
    integer, intent(in) :: level
    logical, intent(out) :: is_done
    integer :: i, new, kept
    is_done = .true.
    do i = 1, width
      do while (t%r(run_at(level, i))%count > 0)
        call drop_first_file(t, run_at(level, i))
      end do
    end do
    new = run_at(level, runs_in_level)
    kept = 0
    if (t%r(new)%count > 0 .and. (level == level_limit .or. run_entries(t, new) <= ishft(small_run, 2*level))) kept = 1
    if (kept == 0 .and. t%r(new)%count > 0) then
      if (t%runs(level + 1) == 2*width) call finish_merge(t, level + 1, is_done)
      if (.not. is_done) return
      t%runs(level + 1) = t%runs(level + 1) + 1
      t%r(run_at(level + 1, t%runs(level + 1))) = t%r(new)
    end if
    if (kept == 1) t%r(run_at(level, 1)) = t%r(new)
    t%r(new)%count = 0
    do i = width + 1, 2*width
      t%r(run_at(level, i - width + kept)) = t%r(run_at(level, i))
      t%r(run_at(level, i))%count = 0
    end do
    t%runs(level) = t%runs(level) - width + kept
    t%is_merging(level) = .false.
    if (t%runs(level) < width) t%credit(level) = 0
  end subroutine end_merge

  ! ------ Whole files

  subroutine read_file(t, n, is_done)  ! into content
    type(index_table), intent(inout) :: t
    integer, intent(in) :: n
    logical, intent(out) :: is_done
    integer :: b, at, bytes, length
    length = file_size(t%f(n)%entries)
    at = 0
    b = 0
    is_done = .true.
    do while (is_done .and. at < length)
      bytes = min(index_block, length - at)
      if (b == 0) bytes = min(index_first, length)
      call read_index_block(t%f(n)%address, length, b, length, t%content(at + 1:at + bytes), is_done)
      at = at + bytes
      b = b + 1
    end do
  end subroutine read_file

  subroutine move_index_files(t, first, behind, is_done)         ! those at these addresses get another place
    type(index_table), intent(inout) :: t
    integer(int64), intent(in) :: first, behind
    logical, intent(out) :: is_done
    integer :: i, j, n
    is_done = .true.
    do i = 1, size(t%r)
      do j = t%r(i)%first, t%r(i)%first + t%r(i)%count - 1
        n = t%list(j)
        if (t%f(n)%address < first .or. t%f(n)%address >= behind) cycle
        call read_file(t, n, is_done)
        if (is_done) call write_index_file(t%content(1:file_size(t%f(n)%entries)), t%f(n)%address, t%f(n)%hash, is_done)
        if (.not. is_done) return
        t%f(n)%is_new = .true.
      end do
    end do
  end subroutine move_index_files

  subroutine check_new_files(t, is_done)             ! by reading them
    type(index_table), intent(inout) :: t
    logical, intent(out) :: is_done
    integer :: i, j
    is_done = .true.
    do i = 1, size(t%r)
      do j = t%r(i)%first, t%r(i)%first + t%r(i)%count - 1
        if (is_done .and. t%f(t%list(j))%is_new) call read_file(t, t%list(j), is_done)
      end do
    end do
  end subroutine check_new_files

  subroutine forget_new_files(t)
    type(index_table), intent(inout) :: t
    integer :: i
    do i = 1, t%file_limit
      t%f(i)%is_new = .false.
    end do
  end subroutine forget_new_files
end module merges
