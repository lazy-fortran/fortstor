! Regions of 64 MiB on the disk, see "Bare disk" in FORMAT.md. Envelopes of packs and index files stand one after another in
! one region until it is full, then a free one follows.
module regions
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: disk_bytes
  implicit none
  private
  public :: region_size, region_count, open_regions, take_all_regions, clear_marks, mark_region, region_of, take_region, &
            take_place, continue_behind, writing_region, free_regions, room_left, rest_of_region

  integer(int64), parameter :: region_size = 67108864_int64
  integer, parameter :: reserved = 2                 ! regions 0 and 1 hold the start records
  integer :: region_count = 0, free_regions = 0
  logical, allocatable :: is_used(:)                 ! region r has the place r + 1
  integer(int64) :: next_place = 0                   ! 0: a new region is needed

contains

  function region_of(address) result(r)
    integer(int64), intent(in) :: address
    integer :: r
    r = int(address/region_size)
  end function region_of

  subroutine open_regions()
    region_count = int(disk_bytes()/region_size)
    if (.not. allocated(is_used)) allocate (is_used(region_count))
    next_place = 0
    call clear_marks()
  end subroutine open_regions

  subroutine take_all_regions()        ! until it is known what is free, nothing can be written
    integer :: r
    do r = 1, region_count
      is_used(r) = .true.
    end do
    free_regions = 0
  end subroutine take_all_regions

  subroutine clear_marks()
    integer :: r
    do r = 1, region_count
      is_used(r) = r <= reserved
    end do
    free_regions = region_count - reserved
    if (next_place > 0) call mark_region(next_place - 1)         ! the last one may be full, then next_place is behind it
  end subroutine clear_marks

  subroutine mark_region(address)
    integer(int64), intent(in) :: address
    integer :: r
    r = region_of(address) + 1
    if (is_used(r)) return
    is_used(r) = .true.
    free_regions = free_regions - 1
  end subroutine mark_region

  subroutine take_region(address)      ! -1 if there is none
    integer(int64), intent(out) :: address
    integer :: r
    address = -1
    do r = 1, region_count
      if (is_used(r)) cycle
      address = (r - 1)*region_size
      call mark_region(address)
      return
    end do
  end subroutine take_region

  function rest_of_region() result(r)  ! bytes behind the last envelope
    integer(int64) :: r
    r = 0
    if (next_place > 0) r = region_size - 1 - mod(next_place - 1, region_size)
  end function rest_of_region

  subroutine take_place(length, address)             ! for an envelope. -1 if there is none
    integer, intent(in) :: length
    integer(int64), intent(out) :: address
    address = next_place
    if (rest_of_region() < length) call take_region(address)
    if (address > 0) next_place = address + length
  end subroutine take_place

  function writing_region() result(r)  ! its place in lists of regions, 0 if there is none
    integer :: r
    r = 0
    if (next_place > 0) r = region_of(next_place - 1) + 1
  end function writing_region

  function room_left() result(r)       ! bytes that may be written before a cleaning has to come. It needs two regions itself
    integer(int64) :: r
    r = max(0, free_regions - 2)*region_size
  end function room_left

  subroutine continue_behind(address)  ! the end of the last envelope that is needed
    integer(int64), intent(in) :: address
    next_place = address
  end subroutine continue_behind
end module regions
