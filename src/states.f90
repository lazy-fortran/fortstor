! States of all files: names that lead to a main folder. The present one has the name files. The last one of each hour and each day
! keeps a name, such as hour-07 and day-28. A day or a month later the name is used again, so nothing has to be cleared away.
module states
  use, intrinsic :: iso_fortran_env, only: int64
  use names, only: set_name, remove_name, find_name, name_count, name_at, names_folder
  use store, only: commit
  implicit none
  private
  public :: find_state, find_files, save_files, keep_state, can_be_kept, forget_states, shorten_history

  character(len=5), parameter :: files_name = 'files', hourly = 'hour-'
  character(len=4), parameter :: daily = 'day-'
  integer, parameter :: length_limit = 60, found_limit = 100
  integer(int64), parameter :: hour = 3600000000000_int64        ! nanoseconds

contains

  subroutine set_text(text, name, length)
    character(len=*), intent(in) :: text
    character(len=1), intent(inout) :: name(:)
    integer, intent(out) :: length
    integer :: i
    length = len(text)
    do i = 1, length
      name(i) = text(i:i)
    end do
  end subroutine set_text

  subroutine find_state(name, hash, time, is_there)  ! hash of its main folder
    character(len=1), intent(in) :: name(:)
    character(len=1), intent(inout) :: hash(:)
    integer(int64), intent(out) :: time
    logical, intent(out) :: is_there
    character(len=1) :: found(found_limit)
    integer :: n, length, kind
    time = 0
    n = find_name(name)
    is_there = n > 0
    if (.not. is_there) return
    call name_at(n, found, length, kind, hash, time)
    is_there = kind == names_folder
  end subroutine find_state

  subroutine find_files(hash, time, is_there)        ! the present ones
    character(len=1), intent(inout) :: hash(:)
    integer(int64), intent(out) :: time
    logical, intent(out) :: is_there
    character(len=1) :: name(found_limit)
    integer :: length
    call set_text(files_name, name, length)
    call find_state(name(1:length), hash, time, is_there)
  end subroutine find_files

  subroutine save_files(hash, time, is_done)         ! this main folder is the present one from now on. Those before stay in the history
    character(len=1), intent(in) :: hash(:)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    character(len=1) :: name(found_limit), old(32)
    integer :: length
    integer(int64) :: before
    logical :: is_there
    call find_files(old, before, is_there)
    if (is_there) then
      if (before/hour /= time/hour) call keep_as(hourly, int(mod(before/hour, 24_int64)), old)
      if (before/(24*hour) /= time/(24*hour)) call keep_as(daily, day_of_month(before/(24*hour)), old)
    end if
    call set_text(files_name, name, length)
    call set_name(name(1:length), names_folder, hash)
    call commit(time, is_done)
  end subroutine save_files

  subroutine keep_as(kind, number, hash)
    character(len=*), intent(in) :: kind
    integer, intent(in) :: number
    character(len=1), intent(in) :: hash(:)
    character(len=1) :: name(found_limit)
    integer :: n
    call set_text(kind, name, n)
    name(n + 1) = achar(48 + number/10)
    name(n + 2) = achar(48 + mod(number, 10))
    call set_name(name(1:n + 2), names_folder, hash)
  end subroutine keep_as

  function day_of_month(days) result(r)              ! days since 1970. The years are counted from March, so that leap days come last
    integer(int64), intent(in) :: days
    integer :: r, left, year
    left = int(mod(days + 719468, 146097_int64))     ! 719468 days from 1 March of year 0 to 1970, 146097 days in 400 years
    year = (left - left/1460 + left/36524 - left/146096)/365
    left = left - (365*year + year/4 - year/100)
    r = left - (153*((5*left + 2)/153) + 2)/5 + 1    ! 153 days in five months from March on
  end function day_of_month

  subroutine keep_state(name, hash, time, is_done)   ! under a name of its own, until the name is removed or used again
    character(len=1), intent(in) :: name(:), hash(:)
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_done
    is_done = can_be_kept(name)
    if (.not. is_done) return
    call set_name(name, names_folder, hash)
    call commit(time, is_done)
  end subroutine keep_state

  function can_be_kept(name) result(r)               ! not the name of the present files
    character(len=1), intent(in) :: name(:)
    logical :: r
    r = size(name) > 0 .and. size(name) <= length_limit
    if (r .and. size(name) == len(files_name)) r = .not. begins_with(name, size(name), files_name)
  end function can_be_kept

  subroutine forget_states(kind)       ! whose name begins so. It takes effect with commit
    character(len=*), intent(in) :: kind
    character(len=1) :: name(found_limit), hash(32)
    integer :: i, length, what
    integer(int64) :: time
    do i = 1, name_count
      call name_at(i, name, length, what, hash, time)
      if (what /= 0 .and. length > len(kind) .and. begins_with(name, length, kind)) call remove_name(name(1:length))
    end do
  end subroutine forget_states

  function begins_with(name, length, kind) result(r)
    character(len=1), intent(in) :: name(:)
    integer, intent(in) :: length
    character(len=*), intent(in) :: kind
    logical :: r
    integer :: i
    r = length >= len(kind)
    if (.not. r) return
    do i = 1, len(kind)
      if (name(i) /= kind(i:i)) r = .false.
    end do
  end function begins_with

  subroutine shorten_history(time, is_shorter)       ! the older half goes, for a full disk
    integer(int64), intent(in) :: time
    logical, intent(out) :: is_shorter
    character(len=1) :: name(found_limit), hash(32)
    integer :: i, k, count, oldest, length, kind
    integer(int64) :: made, least
    count = 0
    do i = 1, name_count
      if (is_history(i)) count = count + 1
    end do
    is_shorter = count > 0
    do k = 1, (count + 1)/2
      oldest = 0
      least = 0
      do i = 1, name_count
        if (.not. is_history(i)) cycle
        call name_at(i, name, length, kind, hash, made)
        if (oldest /= 0 .and. made >= least) cycle
        oldest = i
        least = made
      end do
      call name_at(oldest, name, length, kind, hash, made)
      call remove_name(name(1:length))
    end do
    if (is_shorter) call commit(time, is_shorter)
  end subroutine shorten_history

  function is_history(i) result(r)
    integer, intent(in) :: i
    logical :: r
    character(len=1) :: name(found_limit), hash(32)
    integer :: length, kind
    integer(int64) :: time
    call name_at(i, name, length, kind, hash, time)
    r = begins_with(name, length, hourly) .or. begins_with(name, length, daily)
    if (kind == 0) r = .false.
  end function is_history
end module states
