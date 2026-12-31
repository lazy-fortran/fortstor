! Places of a layered disk that are read once: straight from the objects into the memory of a thread, only the bytes that are asked
! for. No block comes to the local device for them, so who goes through much of a store takes no room there from what is often used
module far_reads
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_parallel, only: parallel_do
  use layer_lock, only: hold, release
  use layer_table, only: part_bytes, region, region_state
  use object_list, only: fetch
  use objects, only: is_answering
  implicit none
  private
  public :: far_bytes, load_far, copy_far

  integer(int64), parameter :: least_gap = 65536     ! fewer bytes between two places come with them. A request costs more
  integer(int64), parameter :: longest_span = 1048576

  type :: span
    integer(int64) :: at = 0
    character(len=1), allocatable :: bytes(:)
    logical :: is_right = .false.
  end type span

  type :: far_bytes                    ! what a thread has loaded last
    private
    type(span), allocatable :: spans(:)
    integer :: count = 0
    logical :: is_patient = .false.
  end type far_bytes

contains

  subroutine load_far(far, at, length, is_patient)   ! all at the same time. What cannot be had now is missing in copy_far
    type(far_bytes), intent(out), target :: far
    integer(int64), intent(in) :: at(:), length(:)   ! each in one region
    logical, intent(in) :: is_patient                ! as in objects
    integer(int64) :: first, behind
    integer :: order(size(at)), i, n
    logical :: is_near
    if (size(at) == 0 .or. .not. is_answering) return
    call put_in_order(at, order)
    allocate (far%spans(size(at)))
    n = 0
    first = 0
    behind = 0
    do i = 1, size(at)
      associate (next => at(order(i)), end => at(order(i)) + length(order(i)))
        is_near = n > 0 .and. next <= behind + least_gap .and. end - first <= longest_span .and. &
                  next/part_bytes == first/part_bytes
        if (.not. is_near) then
          if (n > 0) allocate (far%spans(n)%bytes(behind - first))
          n = n + 1
          first = next
          behind = end
          far%spans(n)%at = first
        end if
        behind = max(behind, end)
      end associate
    end do
    allocate (far%spans(n)%bytes(behind - first))
    far%count = n
    far%is_patient = is_patient
    call parallel_do(load_one, int(n, int64), n, c_loc(far), waiting=.true.)
  end subroutine load_far

  subroutine load_one(item, thread, context)
    integer(int64), intent(in) :: item
    integer, intent(in) :: thread
    type(c_ptr), intent(in) :: context
    type(far_bytes), pointer :: far
    type(region_state) :: state
    associate (unused => thread); end associate
    call c_f_pointer(context, far)
    associate (s => far%spans(item))
      call hold()
      state = region(s%at/part_bytes + 1)
      call release()
      call fetch(state, mod(s%at, part_bytes), s%bytes, s%is_right, far%is_patient)
    end associate
  end subroutine load_one

  subroutine copy_far(far, at, bytes, is_there)
    type(far_bytes), intent(in) :: far
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_there
    integer(int64) :: skip
    integer :: low, high, middle, i
    is_there = .false.
    low = 0                            ! the last span that begins there or before
    high = far%count
    do while (low < high)
      middle = (low + high + 1)/2
      if (far%spans(middle)%at <= at) low = middle
      if (far%spans(middle)%at > at) high = middle - 1
    end do
    if (low == 0) return
    associate (s => far%spans(low))
      skip = at - s%at
      is_there = s%is_right .and. skip + size(bytes) <= size(s%bytes)
      if (.not. is_there) return
      do i = 1, size(bytes)
        bytes(i) = s%bytes(skip + i)
      end do
    end associate
  end subroutine copy_far

  pure subroutine put_in_order(at, order)            ! most of them are in order already
    integer(int64), intent(in) :: at(:)
    integer, intent(out) :: order(size(at))
    integer :: i, k
    do i = 1, size(at)
      k = i
      do while (k > 1)
        if (at(order(k - 1)) <= at(i)) exit
        order(k) = order(k - 1)
        k = k - 1
      end do
      order(k) = i
    end do
  end subroutine put_in_order
end module far_reads
