! The thread that saves a layered disk as objects: as soon as there is much to save, a minute after the last time, or when asked
module layer_thread
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr
  use fortstd_parallel, only: background_t, background_start, background_wait, parallel_do
  use fortstd_status, only: status_t
  use fortstd_system, only: time_now
  use layer_lock, only: hold, release, wait_for_wish, wish_upload, wait_for_upload, tell_change
  use layer_upload, only: upload_all
  use layered_disk, only: bytes_to_upload
  use objects, only: end_puts
  implicit none
  private
  public :: start_uploads, stop_uploads, finish_upload

  integer(int64), parameter :: much = 16777216_int64, second = 1000000000_int64, often = 60*second, longest_pause = 60*second
  integer, parameter :: most_threads = 4             ! a long line carries more over several connections. The servers may be small
  type(background_t) :: background
  abstract interface
    recursive subroutine send_work()
    end subroutine send_work
  end interface
  procedure(send_work), pointer :: send_now => null()
  logical, volatile :: shall_stop = .false.
  integer(int64) :: begun = 0, saved = 0             ! number of the last upload, and of the last one that succeeded

contains

  subroutine start_uploads(is_done)
    logical, intent(out) :: is_done
    type(status_t) :: status
    shall_stop = .false.
    call background_start(background, work, c_null_ptr, status)
    is_done = status%ok()
  end subroutine start_uploads

  subroutine stop_uploads()            ! what is on its way is sent again by the next program that opens the store
    shall_stop = .true.
    call end_puts(.true.)
    call wish_upload()
    call background_wait(background)
    call end_puts(.false.)
  end subroutine stop_uploads

  subroutine work(context)
    type(c_ptr), intent(in) :: context
    integer(int64) :: last, pause
    logical :: is_wished, is_done
    last = 0
    pause = 0
    do while (.not. shall_stop)
      call wait_for_wish(is_wished)
      if (shall_stop) exit
      if (time_now() - last < pause .and. .not. is_wished) cycle
      if (.not. is_wished .and. time_now() - last < often) then
        if (bytes_to_upload() < much) cycle
      end if
      call hold()
      begun = begun + 1
      call release()
      call upload_all(is_done, crew)
      call hold()
      if (is_done) saved = begun
      call release()
      call tell_change(is_done)
      last = time_now()
      pause = min(longest_pause, 2*pause + second)   ! after faults it asks less and less often
      if (is_done) pause = 0
    end do
    if (.false.) print *, transfer(context, 0_int64)
  end subroutine work

  subroutine crew(send, regions)       ! this thread and others
    interface
      recursive subroutine send()
      end subroutine send
    end interface
    integer, intent(in) :: regions
    integer :: threads
    send_now => send
    threads = max(1, min(most_threads, regions))
    call parallel_do(help, int(threads, int64), threads, c_null_ptr, waiting=.true.)
  end subroutine crew

  recursive subroutine help(item, thread, context)
    integer(int64), intent(in) :: item
    integer, intent(in) :: thread
    type(c_ptr), intent(in) :: context
    associate (unused => item, also => thread, neither => context); end associate
    call send_now()
  end subroutine help

  subroutine finish_upload(is_done)    ! by an upload that begins after this call
    logical, intent(out) :: is_done
    integer(int64) :: number
    call hold()
    number = begun + 1
    is_done = .true.
    do while (is_done .and. saved < number)
      call wait_for_upload(is_done)
    end do
    call release()
  end subroutine finish_upload
end module layer_thread
