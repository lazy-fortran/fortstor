! A store in one file or on a device of Linux. The file grows as far as it is written, up to the size that was given at the start.
module store_disk
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_size_t, c_char, c_null_char, c_ptr, c_loc
  implicit none
  private
  public :: disk_bytes, read_disk, write_disk, flush_disk, random_bytes, open_disk, close_disk

  integer(c_int), parameter :: read_and_write = 2, create = 64, close_on_exec = 524288       ! fcntl.h
  integer(c_int), parameter :: alone = 2, at_once = 4            ! sys/file.h
  integer(c_int) :: disk = -1
  integer(int64) :: total = 0
  logical :: is_failing = .false.      ! a flush that failed once may have lost data, and the next one does not tell

  interface
    function c_open(path, flags, mode) bind(c, name='open') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: path(*)
      integer(c_int), value :: flags, mode
      integer(c_int) :: r
    end function c_open
    function c_close(file) bind(c, name='close') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int) :: r
    end function c_close
    function c_lock(file, operation) bind(c, name='flock') result(r)
      import :: c_int
      integer(c_int), value :: file, operation
      integer(c_int) :: r
    end function c_lock
    function c_read(file, bytes, count, at) bind(c, name='pread') result(r)
      import :: c_int, c_ptr, c_size_t, c_int64_t
      integer(c_int), value :: file
      type(c_ptr), value :: bytes
      integer(c_size_t), value :: count
      integer(c_int64_t), value :: at
      integer(c_int64_t) :: r
    end function c_read
    function c_write(file, bytes, count, at) bind(c, name='pwrite') result(r)
      import :: c_int, c_ptr, c_size_t, c_int64_t
      integer(c_int), value :: file
      type(c_ptr), value :: bytes
      integer(c_size_t), value :: count
      integer(c_int64_t), value :: at
      integer(c_int64_t) :: r
    end function c_write
    function c_flush(file) bind(c, name='fdatasync') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int) :: r
    end function c_flush
    function c_flush_all(file) bind(c, name='fsync') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int) :: r
    end function c_flush_all
    function c_random(bytes, count, flags) bind(c, name='getrandom') result(r)
      import :: c_int, c_ptr, c_size_t, c_int64_t
      type(c_ptr), value :: bytes
      integer(c_size_t), value :: count
      integer(c_int), value :: flags
      integer(c_int64_t) :: r
    end function c_random
  end interface

contains

  subroutine open_disk(path, length, is_there)       ! for this program alone. A new file is made if there is none
    character(len=*), intent(in) :: path
    integer(int64), intent(in) :: length
    logical, intent(out) :: is_there
    call close_disk()
    disk = c_open(path//c_null_char, ior(ior(read_and_write, create), close_on_exec), int(o'600', c_int))
    is_there = disk >= 0
    if (is_there) is_there = c_lock(disk, ior(alone, at_once)) == 0
    if (is_there) call keep_name(path, is_there)
    if (.not. is_there) call close_disk()
    total = length
    is_failing = .false.
  end subroutine open_disk

  subroutine keep_name(path, is_done)                ! a new file is lost in a power cut until its folder is written
    character(len=*), intent(in) :: path
    logical, intent(out) :: is_done
    integer(c_int) :: folder, ignored
    integer :: n
    n = index(path, '/', back=.true.)
    if (n == 0) folder = c_open('.'//c_null_char, close_on_exec, 0_c_int)
    if (n > 0) folder = c_open(path(1:n)//c_null_char, close_on_exec, 0_c_int)
    is_done = folder >= 0
    if (is_done) is_done = c_flush_all(folder) == 0
    if (folder >= 0) ignored = c_close(folder)
  end subroutine keep_name

  subroutine close_disk()
    integer(c_int) :: ignored
    if (disk >= 0) ignored = c_close(disk)
    disk = -1
  end subroutine close_disk

  function disk_bytes() result(r)
    integer(int64) :: r
    r = total
  end function disk_bytes

  subroutine read_disk(at, bytes, is_done)           ! what was never written is 0
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), target, contiguous :: bytes(:)
    logical, intent(out) :: is_done
    integer(int64) :: done, now
    is_done = at >= 0 .and. at + size(bytes) <= total
    done = 0
    do while (is_done .and. done < size(bytes))
      now = c_read(disk, c_loc(bytes(done + 1)), size(bytes) - done, at + done)
      is_done = now >= 0
      if (now == 0) bytes(done + 1:) = achar(0)
      if (now == 0) return
      done = done + now
    end do
  end subroutine read_disk

  subroutine write_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in), target, contiguous :: bytes(:)
    logical, intent(out) :: is_done
    integer(int64) :: done, now
    is_done = at >= 0 .and. at + size(bytes) <= total .and. .not. is_failing
    done = 0
    do while (is_done .and. done < size(bytes))
      now = c_write(disk, c_loc(bytes(done + 1)), size(bytes) - done, at + done)
      is_done = now > 0
      done = done + now
    end do
  end subroutine write_disk

  subroutine flush_disk(is_done)
    logical, intent(out) :: is_done
    if (.not. is_failing) is_failing = c_flush(disk) /= 0
    is_done = .not. is_failing
  end subroutine flush_disk

  subroutine random_bytes(b)
    character(len=1), intent(inout), target, contiguous :: b(:)
    integer(int64) :: done, now
    done = 0
    do while (done < size(b))
      now = c_random(c_loc(b(done + 1)), int(min(256_int64, size(b) - done), c_size_t), 0_c_int)
      if (now < 0) error stop 'no random numbers'
      done = done + now
    end do
  end subroutine random_bytes
end module store_disk
