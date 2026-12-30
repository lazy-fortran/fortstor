! Reads of a store in a bucket for a program with many threads. The store serves one thread at a time, so a thread that waits for the
! bucket with the lock of the program would stop all others. Instead, with the lock: only_present(.true.), read, only_present(.false.),
! take_missing. Then without it: fetch_parts, and all again if a part was missing. Only for reading, never around a change.
module cold_reads
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
  use fortstd_parallel, only: background_t, background_start, background_wait
  use kept_blocks, only: hold_here, let_all_go
  use layer_lock, only: hold, release
  use layer_table, only: block_bytes, region_blocks, is_remote
  use layered_disk, only: disk_parts, only_present, take_missing, fetch_part
  implicit none
  private
  public :: disk_parts, only_present, take_missing, fetch_parts, fetch_ahead, keep_blocks, forget_blocks

  integer, parameter :: part_blocks = 16             ! at most in one request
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

  ! ------ What is known to be read soon

  subroutine fetch_ahead(at, length) ! what is not here of these places. A read tells later if something is still missing
    integer(int64), intent(in) :: at(:), length(:)
    type(disk_parts) :: parts
    integer(int64) :: b, behind
    integer :: i
    logical :: is_done, is_far
    behind = -1                        ! the last part ends there
    do i = 1, size(at)
      do b = at(i)/block_bytes, (at(i) + length(i) - 1)/block_bytes
        call hold()
        is_far = is_remote(b + 1)
        call release()
        if (.not. is_far .or. b == behind - 1) cycle
        if (b == behind .and. mod(b, int(region_blocks, int64)) /= 0 .and. parts%length(max(1, parts%count)) &
            < part_blocks*block_bytes) then
          parts%length(parts%count) = parts%length(parts%count) + int(block_bytes)
        else
          if (parts%count == size(parts%at)) then
            call fetch_parts(parts, is_done)
            parts%count = 0
          end if
          parts%count = parts%count + 1
          parts%at(parts%count) = b*block_bytes
          parts%length(parts%count) = int(block_bytes)
        end if
        behind = b + 1
      end do
    end do
    call fetch_parts(parts, is_done)
  end subroutine fetch_ahead

  subroutine keep_blocks(at, length)   ! they stay here once they are here
    integer(int64), intent(in) :: at, length
    integer(int64) :: b
    call hold()
    do b = at/block_bytes, (at + length - 1)/block_bytes
      call hold_here(b)
    end do
    call release()
  end subroutine keep_blocks

  subroutine forget_blocks()           ! those are blocks like all others again
    call hold()
    call let_all_go()
    call release()
  end subroutine forget_blocks
end module cold_reads
