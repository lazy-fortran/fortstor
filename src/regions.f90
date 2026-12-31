! Regions of 64 MiB on the disk, see "Bare disk" in FORMAT.md. Envelopes stand one after another in one region until it is full,
! then a free one follows. Packs with values, packs with nodes of maps, and index files are written to different regions, since
! they die at different speeds.
module regions
  use, intrinsic :: iso_fortran_env, only: int64
  use store_disk, only: disk_bytes, free_region, is_region_ready
  implicit none
  private
  public :: region_size, region_count, open_regions, take_all_regions, clear_marks, mark_region, region_of, take_region, &
            free_unused, take_place, continue_behind, is_being_written, free_regions, room_left, rest_of_region, next_place, &
            for_packs, for_index, for_nodes, hold_region, let_go

  integer(int64), parameter :: region_size = 67108864_int64
  integer, parameter :: reserved = 2                 ! regions 0 and 1 hold the start records
  integer, parameter :: for_packs = 1, for_index = 2, for_nodes = 3
  integer :: region_count = 0, free_regions = 0
  logical, allocatable :: is_used(:)                 ! region r has the place r + 1
  logical, allocatable :: is_held(:)                 ! by the host, see hold_region
  logical, allocatable :: was_used(:)                ! since the device was told last that nothing needs it
  integer(int64) :: next_place(3) = [0, 0, 0]        ! 0: a new region is needed

contains

  function region_of(address) result(r)
    integer(int64), intent(in) :: address
    integer :: r
    r = int(address/region_size)
  end function region_of

  subroutine open_regions()
    integer :: r
    region_count = int(disk_bytes()/region_size)
    if (.not. allocated(is_used)) allocate (is_used(region_count), was_used(region_count), is_held(region_count))
    do r = 1, region_count
      is_held(r) = .false.
      was_used(r) = .true.
    end do
    next_place(for_packs) = 0
    next_place(for_index) = 0
    next_place(for_nodes) = 0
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
    free_regions = 0
    do r = 1, region_count
      is_used(r) = r <= reserved .or. is_held(r)
      if (.not. is_used(r)) free_regions = free_regions + 1
    end do
    do r = 1, 3                        ! the last one may be full, then next_place is behind it
      if (next_place(r) > 0) call mark_region(next_place(r) - 1)
    end do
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
      if (.not. is_region_ready((r - 1)*region_size)) cycle
      address = (r - 1)*region_size
      was_used(r) = .true.
      call mark_region(address)
      return
    end do
  end subroutine take_region

  ! The host gets a region for something that only counts until the store is opened again, such as pages of memory. No start record
  ! names it, so it is free after that. What stands in it must not look like an envelope of this store. -1 if there is none
  subroutine hold_region(address)
    integer(int64), intent(out) :: address
    call take_region(address)
    if (address > 0) is_held(region_of(address) + 1) = .true.
  end subroutine hold_region

  subroutine let_go(address)           ! of a region that the host has held
    integer(int64), intent(in) :: address
    integer :: r
    r = region_of(address) + 1
    if (.not. is_held(r)) return
    is_held(r) = .false.
    is_used(r) = .false.
    free_regions = free_regions + 1
  end subroutine let_go

  subroutine free_unused()             ! regions that neither start record needs any more. The device can use their room
    integer :: r
    do r = 1, region_count
      if (was_used(r) .and. .not. is_used(r)) call free_region((r - 1)*region_size)
      was_used(r) = is_used(r)
    end do
  end subroutine free_unused

  function rest_of_region(goal) result(r)            ! bytes behind the last envelope
    integer, intent(in) :: goal
    integer(int64) :: r
    r = 0
    if (next_place(goal) > 0) r = region_size - 1 - mod(next_place(goal) - 1, region_size)
  end function rest_of_region

  subroutine take_place(goal, length, address)       ! for an envelope. -1 if there is none
    integer, intent(in) :: goal, length
    integer(int64), intent(out) :: address
    address = next_place(goal)
    if (rest_of_region(goal) < length) call take_region(address)
    if (address > 0) next_place(goal) = address + length
  end subroutine take_place

  function is_being_written(r) result(is_one)        ! region with the place r in lists
    integer, intent(in) :: r
    logical :: is_one
    integer :: goal
    is_one = .false.
    do goal = 1, 3
      if (next_place(goal) > 0) is_one = is_one .or. region_of(next_place(goal) - 1) + 1 == r
    end do
  end function is_being_written

  function room_left() result(r)       ! bytes that may be written before a cleaning has to come. It needs three regions itself
    integer(int64) :: r
    r = max(0, free_regions - 3)*region_size
  end function room_left

  subroutine continue_behind(goal, address)          ! the end of the last envelope that is needed
    integer, intent(in) :: goal
    integer(int64), intent(in) :: address
    next_place(goal) = address
  end subroutine continue_behind
end module regions
