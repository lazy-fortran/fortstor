! Reads of a store in a bucket for a program with many threads. The store serves one thread at a time, so a thread that waits for the
! bucket with the lock of the program would stop all others. Instead, with the lock: only_present(.true.), read, only_present(.false.),
! take_missing. Then without it: fetch_parts, and all again if a part was missing. Only for reading, never around a change.
module cold_reads
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
  use fortstd_parallel, only: background_t, background_start, background_wait
  use layered_disk, only: disk_parts, only_present, take_missing, fetch_part
  implicit none
  private
  public :: disk_parts, only_present, take_missing, fetch_parts

  type :: fetch
    integer(int64) :: at = 0
    integer :: length = 0
    logical :: is_done = .false.
  end type fetch

contains

  subroutine fetch_parts(parts, is_done)             ! all at the same time. As many as there are connections go on their way
    type(disk_parts), intent(in) :: parts
    logical, intent(out) :: is_done
    type(fetch), target :: f(parts%count)
    type(background_t) :: thread(parts%count)
    integer :: i
    do i = 1, parts%count
      f(i)%at = parts%at(i)
      f(i)%length = parts%length(i)
      if (i > 1) call background_start(thread(i), run, c_loc(f(i)))
    end do
    if (parts%count > 0) call run(c_loc(f(1)))
    do i = 2, parts%count
      call background_wait(thread(i))
    end do
    is_done = all(f%is_done)
  end subroutine fetch_parts

  subroutine run(context)
    type(c_ptr), intent(in) :: context
    type(fetch), pointer :: f
    call c_f_pointer(context, f)
    call fetch_part(f%at, f%length, f%is_done)
  end subroutine run
end module cold_reads
