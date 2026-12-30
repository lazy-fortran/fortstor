! One thread at a time changes the table of a layered disk. Whoever needs room waits until an upload has gone on
module layer_lock
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_parallel, only: lock_t, bell_t, lock_take, lock_give, bell_wait, bell_ring
  implicit none
  private
  public :: hold, release, wait_for_upload, tell_change, wait_for_wish, wish_upload

  integer(int64), parameter :: patience = 120        ! seconds without any change
  integer(int64), parameter :: second = 1000000000_int64
  type(lock_t) :: lock
  type(bell_t) :: changed, wished
  integer(int64) :: changes = 0, failures = 0
  logical :: is_wished = .false.

contains

  subroutine hold()
    call lock_take(lock)
  end subroutine hold

  subroutine release()
    call lock_give(lock)
  end subroutine release

  subroutine wait_for_upload(is_done)  ! until some of it is done. The caller has the lock
    logical, intent(out) :: is_done
    integer(int64) :: before, failed, i
    before = changes
    failed = failures
    is_wished = .true.
    call bell_ring(wished)
    do i = 1, patience
      if (changes /= before .or. failures /= failed) exit
      call bell_wait(changed, lock, second)
    end do
    is_done = changes /= before
  end subroutine wait_for_upload

  subroutine tell_change(is_done)      ! a part is uploaded, or the upload has failed
    logical, intent(in) :: is_done
    call lock_take(lock)
    if (is_done) changes = changes + 1
    if (.not. is_done) failures = failures + 1
    call bell_ring(changed, for_all=.true.)
    call lock_give(lock)
  end subroutine tell_change

  subroutine wish_upload()
    call lock_take(lock)
    is_wished = .true.
    call bell_ring(wished)
    call lock_give(lock)
  end subroutine wish_upload

  subroutine wait_for_wish(is_one)     ! for a second at most
    logical, intent(out) :: is_one
    call lock_take(lock)
    if (.not. is_wished) call bell_wait(wished, lock, second)
    is_one = is_wished
    is_wished = .false.
    call lock_give(lock)
  end subroutine wait_for_wish
end module layer_lock
