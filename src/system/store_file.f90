! A store in one file or on a device, by fortstd on Linux, macOS and Windows. The file grows as far as it is written, up to the
! size that was given at the start
module store_disk
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_status, only: status_t
  use fortstd_system, only: file_t, file_open, file_close, file_lock, file_read_at, file_write_at, file_sync, folder_sync, &
                            OPEN_READ_WRITE, CREATE_IF_MISSING, system_bytes => random_bytes
  implicit none
  private
  public :: disk_bytes, read_disk, write_disk, flush_disk, random_bytes, open_disk, close_disk

  type(file_t) :: disk
  integer(int64) :: total = 0
  logical :: is_failing = .false.      ! a flush that failed once may have lost data, and the next one does not tell

contains

  subroutine open_disk(path, length, is_there)       ! for this program alone. A new file is made if there is none
    character(len=*), intent(in) :: path
    integer(int64), intent(in) :: length
    logical, intent(out) :: is_there
    type(status_t) :: status
    integer :: n
    call close_disk()
    call file_open(disk, path, OPEN_READ_WRITE, status, CREATE_IF_MISSING, permissions=int(o'600'))
    is_there = status%ok()
    if (.not. is_there) return
    call file_lock(disk, status, wait=.false.)
    n = index(path, '/', back=.true.)                ! a new file is lost in a power cut until its folder is written
    if (status%ok() .and. n == 0) call folder_sync('.', status)
    if (status%ok() .and. n > 0) call folder_sync(path(1:n), status)
    is_there = status%ok()
    if (.not. is_there) call close_disk()
    total = length
    is_failing = .false.
  end subroutine open_disk

  subroutine close_disk()
    type(status_t) :: ignored
    call file_close(disk, ignored)
  end subroutine close_disk

  function disk_bytes() result(r)
    integer(int64) :: r
    r = total
  end function disk_bytes

  subroutine read_disk(at, bytes, is_done)           ! what was never written is 0
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer(int64) :: got
    is_done = at >= 0 .and. at + size(bytes) <= total
    if (.not. is_done) return
    call file_read_at(disk, at, bytes, size(bytes, kind=int64), got, status)
    is_done = status%ok()
    bytes(got + 1:) = achar(0)
  end subroutine read_disk

  subroutine write_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    is_done = at >= 0 .and. at + size(bytes) <= total .and. .not. is_failing
    if (is_done) call file_write_at(disk, at, bytes, size(bytes, kind=int64), status)
    is_done = is_done .and. status%ok()
  end subroutine write_disk

  subroutine flush_disk(is_done)
    logical, intent(out) :: is_done
    type(status_t) :: status
    if (.not. is_failing) call file_sync(disk, status)
    is_failing = is_failing .or. .not. status%ok()
    is_done = .not. is_failing
  end subroutine flush_disk

  subroutine random_bytes(b)
    character(len=1), intent(inout), contiguous :: b(:)
    type(status_t) :: status
    call system_bytes(b, size(b, kind=int64), status)
    if (.not. status%ok()) error stop 'no random numbers'
  end subroutine random_bytes
end module store_disk
