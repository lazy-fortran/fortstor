! How many requests of which nobody waits for the answer may be on their way at the same time. The servers of a bucket may be small
! and have others to serve. As long as they answer fast there is slowly more, and less at once when they get slow or fail
module request_pace
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: pace, learn

  integer, parameter, public :: least_requests = 2, most_requests = 32
  integer(int64), parameter :: telling_bytes = 65536           ! a longer answer tells more about the line than about the servers
  integer(int64), parameter :: slow = 1000000000_int64         ! nanoseconds. A hard disk with little to do answers in 20 ms

  type :: pace
    integer :: limit = 8
    integer :: right = 0               ! fast answers since the last change
    integer(int64) :: changed = -1     ! when there were less at last. What began before tells nothing about it
  end type pace

contains

  pure subroutine learn(x, bytes, begun, now, is_right)
    type(pace), intent(inout) :: x
    integer(int64), intent(in) :: bytes, begun, now            ! nanoseconds
    logical, intent(in) :: is_right    ! the bucket answered
    logical :: is_slow
    if (begun <= x%changed) return
    is_slow = .not. is_right .or. (bytes <= telling_bytes .and. now - begun > slow)
    if (is_slow) then
      x%limit = max(least_requests, x%limit/2)
      x%right = 0
      x%changed = now
    else if (bytes <= telling_bytes) then
      x%right = x%right + 1
      if (x%right < 4*x%limit) return
      x%limit = min(most_requests, x%limit + 1)
      x%right = 0
    end if
  end subroutine learn
end module request_pace
