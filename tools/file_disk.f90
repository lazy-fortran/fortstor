! A store in a file or on a device of Linux, only for reading. The store of a FortOS stick begins behind its partitions
module store_disk
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: disk_bytes, read_disk, write_disk, flush_disk, random_bytes, free_region, is_region_ready, open_disk, &
            give_back, give_back_numbers, &
            read_ahead, keep_near, forget_near

  integer(int64), parameter :: of_a_stick = 98304_int64*512
  integer(int64) :: base = 0, total = 0
  integer :: disk = -1

contains

  subroutine open_disk(path, is_there)
    character(len=*), intent(in) :: path
    logical, intent(out) :: is_there
    integer :: status
    open (newunit=disk, file=path, access='stream', form='unformatted', status='old', action='read', iostat=status)
    is_there = status == 0
    if (.not. is_there) return
    call measure(path)
    call look_for_store(0_int64, is_there)
    if (.not. is_there) call look_for_store(of_a_stick, is_there)
    total = total - base
  end subroutine open_disk

  subroutine measure(path)             ! the size of a device stands in /sys, in units of 512 bytes
    character(len=*), intent(in) :: path
    integer :: status, sys
    inquire (disk, size=total)
    if (total > 0) return
    open (newunit=sys, file='/sys/class/block/'//path(index(path, '/', back=.true.) + 1:)//'/size', status='old', action='read', &
          iostat=status)
    if (status == 0) read (sys, *, iostat=status) total
    if (status == 0) total = total*512
  end subroutine measure

  subroutine look_for_store(start, is_there)         ! by one of its two key pages
    integer(int64), intent(in) :: start
    logical, intent(out) :: is_there
    character(len=8) :: mark
    integer :: i, status
    base = start
    is_there = .false.
    do i = 0, 1
      read (disk, pos=start + i*67108864_int64 + 4097, iostat=status) mark
      if (status == 0) is_there = is_there .or. mark == 'fstkeys1'
    end do
  end subroutine look_for_store

  function disk_bytes() result(r)
    integer(int64) :: r
    r = total
  end function disk_bytes

  subroutine read_disk(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    integer :: status
    is_done = at >= 0 .and. at + size(bytes) <= total
    if (.not. is_done) return
    read (disk, pos=base + at + 1, iostat=status) bytes
    is_done = status == 0
  end subroutine read_disk

  subroutine read_ahead(at, length)    ! every place is equally near
    integer(int64), intent(in) :: at(:), length(:)
    if (size(at) /= size(length)) stop 1
  end subroutine read_ahead

  subroutine keep_near(at, length)
    integer(int64), intent(in) :: at, length
    if (at < 0 .or. length < 1) stop 1
  end subroutine keep_near

  subroutine forget_near()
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
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = at < 0 .and. size(bytes) < 0
  end subroutine write_disk

  subroutine flush_disk(is_done)
    logical, intent(out) :: is_done
    is_done = .false.
  end subroutine flush_disk

  subroutine free_region(address)      ! nothing is changed here
    integer(int64), intent(in) :: address
    if (address < 0) error stop "no region"
  end subroutine free_region

  function is_region_ready(address) result(is_ready)
    integer(int64), intent(in) :: address
    logical :: is_ready
    is_ready = address < 0
  end function is_region_ready

  subroutine random_bytes(b)           ! only what is written needs them
    character(len=1), intent(inout) :: b(:)
    integer :: i
    do i = 1, size(b)
      b(i) = achar(0)
    end do
  end subroutine random_bytes
end module store_disk
