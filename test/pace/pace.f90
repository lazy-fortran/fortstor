! Servers that need longer the more requests they have get as many as they answer in time, and few when they fail
program test_pace
  use, intrinsic :: iso_fortran_env, only: int64
  use request_pace
  implicit none
  integer(int64), parameter :: ms = 1000000
  integer(int64) :: now = 0
  type(pace) :: x
  integer :: i, high, low
  call answer(x, 5000, 30, .true.)
  call check(x%limit == most_requests, 'fast servers get the most')
  high = 0
  low = most_requests
  do i = 1, 5000                       ! each request on its way costs 100 ms: ten are in time
    call answer(x, 1, 100*x%limit, .true.)
    if (i > 100) high = max(high, x%limit)
    if (i > 100) low = min(low, x%limit)
  end do
  call check(high == 11 .and. low == 5, 'slow servers get what they can do')
  do i = 1, 12                         ! all of these began before the first one failed
    call learn(x, 4096_int64, now - 100*ms, now, .false.)
  end do
  call check(x%limit >= low/2, 'one failure of many requests counts once')
  call answer(x, 20, 1, .false.)
  call check(x%limit == least_requests, 'servers that fail get few')
  call answer(x, 5000, 30, .true.)
  call check(x%limit == most_requests, 'they come back')
  now = now + 9000*ms
  call learn(x, 1048576_int64, now - 8000*ms, now, .true.)
  call check(x%limit == most_requests, 'a long answer may take its time')
  print '(a)', 'the pace is right'

contains

  subroutine answer(x, times, took, is_right)        ! short ones, one after another
    type(pace), intent(inout) :: x
    integer, intent(in) :: times, took               ! milliseconds
    logical, intent(in) :: is_right
    integer(int64) :: begun
    integer :: i
    do i = 1, times
      begun = now + 1
      now = now + took*ms
      call learn(x, 4096_int64, begun, now, is_right)
    end do
  end subroutine answer

  subroutine check(is_right, text)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: text
    if (is_right) return
    print '(a, i0, a, i0, a, i0)', 'FAILS: '//text//', limit ', x%limit, ', low ', low, ', high ', high
    error stop
  end subroutine check
end program test_pace
