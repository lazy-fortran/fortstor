! A store in one file or on a device, by fortstd on Linux, macOS and Windows. Either all of it is there, and the file grows as far
! as it is written, or objects in a bucket hold everything and the file only what is new or often used, within a limit
module store_disk
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_status, only: status_t
  use fortstd_system, only: file_t, file_open, file_close, file_lock, file_read_at, file_write_at, file_sync, file_free_part, &
                            folder_sync, OPEN_READ_WRITE, CREATE_IF_MISSING, system_bytes => random_bytes
  use cold_reads, only: fetch_ahead, keep_blocks, forget_blocks
  use layer_lock, only: hold, release
  use layer_table, only: block_bytes, part_bytes, region
  use layer_thread, only: start_uploads, stop_uploads, finish_upload
  use layered_disk, only: open_layered, layered_read, layered_write, layered_flush, layered_free, is_layered_ready, layered_room, &
                          blocks_held, bytes_to_upload
  use local_device, only: open_device, close_device
  use objects, only: open_objects, is_answering
  use present_reads, only: read_present
  implicit none
  private
  public :: disk_bytes, read_disk, write_disk, flush_disk, free_region, is_region_ready, random_bytes, open_disk, close_disk, &
            give_back, give_back_numbers, &
            read_ahead, keep_near, forget_near, read_here, &
            open_layered_disk, room_on_disk, upload_disk, bucket_state, disk_use, bucket_place

  type :: bucket_place                 ! names of objects begin with prefix, which ends with /. url: see s3_open
    character(len=:), allocatable :: url, name, region, key, secret, prefix
  end type bucket_place

  type(file_t) :: disk
  integer(int64) :: total = 0
  logical :: is_failing = .false.      ! a flush that failed once may have lost data, and the next one does not tell
  logical :: is_layered = .false.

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

  ! The file holds at most local_bytes, and beside it lies a journal of some MiB. If both are missing, the store is made again from
  ! the objects. Only one program at a time may write to a bucket place
  subroutine open_layered_disk(path, length, local_bytes, place, is_there)
    character(len=*), intent(in) :: path
    integer(int64), intent(in) :: length, local_bytes
    type(bucket_place), intent(in) :: place
    logical, intent(out) :: is_there
    call close_disk()
    call open_objects(place%url, place%name, place%region, place%key, place%secret, place%prefix, is_there)
    if (is_there) call open_device(path, is_there)
    if (.not. is_there) return
    call open_layered(int(length/part_bytes), local_bytes, is_there)
    if (is_there) call start_uploads(is_there)
    if (.not. is_there) call close_device()
    if (.not. is_there) return
    total = length
    is_layered = .true.
  end subroutine open_layered_disk

  subroutine close_disk()              ! what was not uploaded waits in the file
    type(status_t) :: ignored
    if (is_layered) call stop_uploads()
    if (is_layered) call close_device()
    is_layered = .false.
    call file_close(disk, ignored)
  end subroutine close_disk

  function disk_bytes() result(r)
    integer(int64) :: r
    r = total
  end function disk_bytes

  function room_on_disk() result(r)    ! bytes that can be written at once. Without a limit it is the size of the store
    integer(int64) :: r
    r = total
    if (is_layered) r = layered_room()
  end function room_on_disk

  subroutine bucket_state(waiting, is_right)         ! waiting: bytes without an object. is_right: the last request had an answer
    integer(int64), intent(out) :: waiting
    logical, intent(out) :: is_right
    waiting = 0
    if (is_layered) waiting = bytes_to_upload()
    is_right = is_answering
  end subroutine bucket_state

  subroutine disk_use(here, stored)    ! bytes that the file takes, and that objects hold. Both 0 without a bucket
    integer(int64), intent(out) :: here, stored
    here = 0
    stored = 0
    if (.not. is_layered) return
    call hold()
    here = blocks_held*block_bytes
    stored = sum(region%uploaded)
    call release()
  end subroutine disk_use

  subroutine upload_disk(is_done)      ! returns when the objects hold everything written so far
    logical, intent(out) :: is_done
    is_done = .true.
    if (is_layered) call finish_upload(is_done)
  end subroutine upload_disk

  subroutine read_disk(at, bytes, is_done)           ! what was never written is 0
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer(int64) :: got
    is_done = at >= 0 .and. at + size(bytes) <= total
    if (is_done .and. is_layered) call layered_read(at, bytes, is_done)
    if (.not. is_done .or. is_layered) return
    call file_read_at(disk, at, bytes, size(bytes, kind=int64), got, status)
    is_done = status%ok()
    bytes(got + 1:) = achar(0)
  end subroutine read_disk

  ! Several threads at a time and beside a change. Only what is in the file, and nobody promises that it still belongs together
  subroutine read_here(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    is_done = at >= 0 .and. at + size(bytes) <= total
    if (.not. is_done) return
    if (is_layered) call read_present(at, bytes, is_done)
    if (.not. is_layered) call read_disk(at, bytes, is_done)
  end subroutine read_here

  ! ------ For the next start, which shall not wait for a bucket again and again

  subroutine read_ahead(at, length)    ! these places will be read next
    integer(int64), intent(in) :: at(:), length(:)
    if (is_layered) call fetch_ahead(at, length)
  end subroutine read_ahead

  subroutine keep_near(at, length)     ! the next start reads this place. At most a quarter of the file and 1 GiB hold such places
    integer(int64), intent(in) :: at, length
    if (is_layered) call keep_blocks(at, length)
  end subroutine keep_near

  subroutine forget_near()             ! all of them
    if (is_layered) call forget_blocks()
  end subroutine forget_near

  subroutine give_back(bytes)          ! their content is not needed any more. A system with little memory may take it
    character(len=1), intent(inout) :: bytes(:)
    if (size(bytes) < 0) stop 1
  end subroutine give_back

  subroutine give_back_numbers(numbers)
    integer(int64), intent(inout) :: numbers(:)
    if (size(numbers) < 0) stop 1
  end subroutine give_back_numbers

  subroutine write_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(in), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    is_done = at >= 0 .and. at + size(bytes) <= total .and. .not. is_failing
    if (is_done .and. is_layered) call layered_write(at, bytes, is_done)
    if (.not. is_done .or. is_layered) return
    call file_write_at(disk, at, bytes, size(bytes, kind=int64), status)
    is_done = status%ok()
  end subroutine write_disk

  subroutine flush_disk(is_done)
    logical, intent(out) :: is_done
    type(status_t) :: status
    if (is_layered) then
      call layered_flush(is_done)
      return
    end if
    if (.not. is_failing) call file_sync(disk, status)
    is_failing = is_failing .or. .not. status%ok()
    is_done = .not. is_failing
  end subroutine flush_disk

  subroutine free_region(address)      ! nothing needs its 64 MiB any more. A file system that cannot free them keeps them
    integer(int64), intent(in) :: address
    type(status_t) :: ignored
    if (is_layered) call layered_free(address)
    if (.not. is_layered) call file_free_part(disk, address, part_bytes, ignored)
  end subroutine free_region

  function is_region_ready(address) result(is_ready)             ! for new content. An upload may still read the old one
    integer(int64), intent(in) :: address
    logical :: is_ready
    is_ready = .true.
    if (is_layered) is_ready = is_layered_ready(address)
  end function is_region_ready

  subroutine random_bytes(b)
    character(len=1), intent(inout), contiguous :: b(:)
    type(status_t) :: status
    call system_bytes(b, size(b, kind=int64), status)
    if (.not. status%ok()) error stop 'no random numbers'
  end subroutine random_bytes
end module store_disk
