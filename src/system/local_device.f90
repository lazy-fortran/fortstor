! The fast part of a layered disk: a file with holes, and beside it the journal, whose name ends with .journal
module local_device
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_status, only: status_t
  use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, file_read_at, file_read_at_hand, file_write_at, &
                            file_sync, file_info, file_free_part, file_exists, folder_sync, name_rename, OPEN_READ_WRITE, &
                            CREATE_IF_MISSING, CREATE_OR_EMPTY, random_bytes
  implicit none
  private
  public :: open_device, close_device, is_device_empty, device_read, device_read_at_hand, device_write, device_sync, &
            device_free, random_number_64, read_journal, append_journal, sync_journal, replace_journal

  type(file_t) :: disk, journal
  character(len=:), allocatable :: journal_name, folder
  logical :: is_failing = .false.      ! a sync that failed once may have lost data, and the next one does not tell

contains

  subroutine open_device(path, is_done)              ! for this program alone. It has to be able to give parts of the file back
    character(len=*), intent(in) :: path
    logical, intent(out) :: is_done
    type(status_t) :: status
    call close_device()
    is_failing = .false.
    journal_name = path//'.journal'
    folder = '.'
    if (index(path, '/') > 0) folder = path(1:index(path, '/', back=.true.))
    call file_open(disk, path, OPEN_READ_WRITE, status, CREATE_IF_MISSING, permissions=int(o'600'))
    if (status%ok()) call file_lock(disk, status, wait=.false.)
    if (status%ok()) call folder_sync(folder, status)
    is_done = status%ok()
    if (is_done .and. .not. file_exists(journal_name)) call try_free(is_done)
    if (.not. is_done) call close_device()
  end subroutine open_device

  subroutine try_free(is_done)         ! whether the file system can do it, with the file that becomes the journal
    logical, intent(out) :: is_done
    type(file_t) :: new
    type(status_t) :: status, ignored
    character(len=1) :: b(65536)
    b = 'x'
    call file_open(new, journal_name//'.new', OPEN_READ_WRITE, status, CREATE_OR_EMPTY, permissions=int(o'600'))
    if (status%ok()) call file_write_at(new, 0_int64, b, size(b, kind=int64), status)
    if (status%ok()) call file_free_part(new, 0_int64, size(b, kind=int64), status)
    is_done = status%ok()
    call file_close(new, ignored)
  end subroutine try_free

  subroutine close_device()
    type(status_t) :: ignored
    call file_close(journal, ignored)
    call file_close(disk, ignored)
  end subroutine close_device

  function is_device_empty() result(r)
    logical :: r
    type(file_info_t) :: info
    type(status_t) :: status
    call file_info(disk, info, status)
    r = status%ok() .and. info%size == 0
  end function is_device_empty

  subroutine device_read(at, bytes, is_done)         ! what was never written is 0
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer(int64) :: got
    call file_read_at(disk, at, bytes, size(bytes, kind=int64), got, status)
    is_done = status%ok()
    bytes(got + 1:) = achar(0)
  end subroutine device_read

  subroutine device_read_at_hand(at, bytes, is_done) ! not done: some of it is not in memory, or it cannot be read
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer(int64) :: got
    logical :: is_at_hand
    call file_read_at_hand(disk, at, bytes, size(bytes, kind=int64), got, is_at_hand, status)
    is_done = is_at_hand .and. status%ok()
    if (is_done) bytes(got + 1:) = achar(0)
  end subroutine device_read_at_hand

  subroutine device_write(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    is_done = .not. is_failing
    if (is_done) call file_write_at(disk, at, bytes, size(bytes, kind=int64), status)
    is_done = is_done .and. status%ok()
  end subroutine device_write

  subroutine device_sync(is_done)
    logical, intent(out) :: is_done
    call sync(disk, is_done)
  end subroutine device_sync

  subroutine sync(file, is_done)
    type(file_t), intent(in) :: file
    logical, intent(out) :: is_done
    type(status_t) :: status
    if (.not. is_failing) call file_sync(file, status)
    is_failing = is_failing .or. .not. status%ok()
    is_done = .not. is_failing
  end subroutine sync

  subroutine device_free(at, length, is_done)
    integer(int64), intent(in) :: at, length
    logical, intent(out) :: is_done
    type(status_t) :: status
    call file_free_part(disk, at, length, status)
    is_done = status%ok()
  end subroutine device_free

  subroutine random_number_64(n)
    integer(int64), intent(out) :: n
    character(len=1) :: b(8)
    type(status_t) :: status
    call random_bytes(b, 8_int64, status)
    if (.not. status%ok()) error stop 'no random numbers'
    n = transfer(b, n)
  end subroutine random_number_64

  ! ------ Journal

  subroutine read_journal(b, is_there)
    character(len=1), allocatable, intent(out) :: b(:)
    logical, intent(out) :: is_there
    type(status_t) :: status
    type(file_info_t) :: info
    integer(int64) :: got
    is_there = file_exists(journal_name)
    if (.not. is_there) return
    call file_open(journal, journal_name, OPEN_READ_WRITE, status)
    if (status%ok()) call file_info(journal, info, status)
    is_there = status%ok()
    if (.not. is_there) return
    allocate (b(info%size))
    call file_read_at(journal, 0_int64, b, info%size, got, status)
    is_there = status%ok() .and. got == info%size
  end subroutine read_journal

  subroutine append_journal(at, b, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in), contiguous :: b(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    is_done = .not. is_failing
    if (is_done) call file_write_at(journal, at, b, size(b, kind=int64), status)
    is_done = is_done .and. status%ok()
  end subroutine append_journal

  subroutine sync_journal(is_done)
    logical, intent(out) :: is_done
    call sync(journal, is_done)
  end subroutine sync_journal

  subroutine replace_journal(b, is_done)             ! after a power cut the old one is there or the new one
    character(len=1), intent(in), contiguous :: b(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    type(file_t) :: new
    call file_open(new, journal_name//'.new', OPEN_READ_WRITE, status, CREATE_OR_EMPTY, permissions=int(o'600'))
    if (status%ok()) call file_write_at(new, 0_int64, b, size(b, kind=int64), status)
    is_done = status%ok()
    if (is_done) call sync(new, is_done)
    call file_close(new, status)
    call file_close(journal, status)
    if (is_done) call name_rename(journal_name//'.new', journal_name, status)
    if (is_done .and. status%ok()) call folder_sync(folder, status)
    is_failing = is_failing .or. .not. status%ok()   ! nobody knows which one is there
    call file_open(journal, journal_name, OPEN_READ_WRITE, status)
    is_done = is_done .and. status%ok() .and. .not. is_failing
  end subroutine replace_journal
end module local_device
