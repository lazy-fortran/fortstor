! Which blocks stay on the local device when its room is used up. All have the same size and cost the same to fetch again, so only
! the number of their uses counts. Source: Yang, Zhang, Qiu, Yue, Rashmi, FIFO Queues are All You Need for Cache Eviction (2023):
! a new block waits in a short queue and goes first unless it is used again, so reading everything once pushes out nothing else.
! What the next start reads is used only once, so it is held here until something else takes its part.
module kept_blocks
  use, intrinsic :: iso_fortran_env, only: int8, int64
  implicit none
  private
  public :: open_kept, enter_block, use_block, leave_block, next_to_go, hold_here, let_all_go, most_held

  integer(int8), parameter :: count_bits = 3_int8, is_kept = 4_int8, is_queued = 8_int8, was_here = 16_int8, &
                              is_fixed = 32_int8
  type :: queue                        ! a ring that grows
    integer(int64), allocatable :: block(:)
    integer(int64) :: first = 0, count = 0
  end type queue
  type(queue) :: short, long, gone     ! gone: those that left the short one lately
  integer(int8), allocatable :: state(:)             ! of block b at the place b + 1
  integer(int64), allocatable :: fixed(:)            ! blocks that may not go. There is room for a limited number
  integer(int64) :: held = 0, most_held = 0

contains

  subroutine open_kept(blocks, most)   ! most: that may be held
    integer(int64), intent(in) :: blocks, most
    if (allocated(state)) deallocate (state, fixed)
    allocate (state(blocks), source=0_int8)
    allocate (fixed(most))
    most_held = most
    held = 0
    call empty(short)
    call empty(long)
    call empty(gone)
  end subroutine open_kept

  subroutine empty(q)
    type(queue), intent(inout) :: q
    if (.not. allocated(q%block)) allocate (q%block(1024))
    q%first = 0
    q%count = 0
  end subroutine empty

  subroutine append(q, b)
    type(queue), intent(inout) :: q
    integer(int64), intent(in) :: b
    integer(int64), allocatable :: larger(:)
    integer(int64) :: i, room
    room = size(q%block, kind=int64)
    if (q%count == room) then
      allocate (larger(2*room))
      do i = 1, room
        larger(i) = q%block(mod(q%first + i - 1, room) + 1)
      end do
      call move_alloc(larger, q%block)
      q%first = 0
      room = 2*room
    end if
    q%block(mod(q%first + q%count, room) + 1) = b
    q%count = q%count + 1
  end subroutine append

  subroutine take_first(q, b)
    type(queue), intent(inout) :: q
    integer(int64), intent(out) :: b
    b = q%block(q%first + 1)
    q%first = mod(q%first + 1, size(q%block, kind=int64))
    q%count = q%count - 1
  end subroutine take_first

  subroutine enter_block(b)            ! it is on the local device and may go from now on
    integer(int64), intent(in) :: b
    integer(int8) :: s
    s = state(b + 1)
    if (iand(s, is_kept) /= 0) return
    state(b + 1) = ior(iand(s, count_bits + is_queued + is_fixed), is_kept)
    if (iand(s, is_queued) /= 0) return              ! it left without passing through the queue and has its old place
    state(b + 1) = ior(state(b + 1), is_queued)
    if (iand(s, was_here) /= 0) call append(long, b)
    if (iand(s, was_here) == 0) call append(short, b)
  end subroutine enter_block

  subroutine use_block(b)              ! also before it may go
    integer(int64), intent(in) :: b
    if (iand(state(b + 1), count_bits) < count_bits) state(b + 1) = state(b + 1) + 1_int8
  end subroutine use_block

  subroutine leave_block(b)            ! something else will be written there
    integer(int64), intent(in) :: b
    state(b + 1) = iand(state(b + 1), is_queued + is_fixed)
  end subroutine leave_block

  subroutine next_to_go(b)             ! -1: none may go
    integer(int64), intent(out) :: b
    integer(int8) :: s
    logical :: from_short
    do while (short%count + long%count > 0)
      from_short = short%count > 0 .and. (long%count == 0 .or. 10*short%count >= short%count + long%count)
      if (from_short) call take_first(short, b)
      if (.not. from_short) call take_first(long, b)
      s = state(b + 1)
      if (iand(s, is_kept) == 0 .or. iand(s, is_fixed) /= 0) then           ! let_all_go brings it back
        state(b + 1) = iand(s, not(is_queued))
      else if (from_short .and. iand(s, count_bits) > 1) then
        state(b + 1) = iand(s, not(count_bits))
        call append(long, b)
      else if (.not. from_short .and. iand(s, count_bits) > 0) then
        state(b + 1) = s - 1_int8
        call append(long, b)
      else
        state(b + 1) = 0
        if (from_short) call remember(b)
        return
      end if
    end do
    b = -1
  end subroutine next_to_go

  subroutine hold_here(b)              ! here or not yet. Without room it is a block like all others
    integer(int64), intent(in) :: b
    if (iand(state(b + 1), is_fixed) /= 0 .or. held == most_held) return
    state(b + 1) = ior(state(b + 1), is_fixed)
    held = held + 1
    fixed(held) = b
  end subroutine hold_here

  subroutine let_all_go()
    integer(int64) :: i, b
    do i = 1, held
      b = fixed(i)
      state(b + 1) = iand(state(b + 1), not(is_fixed))
      if (iand(state(b + 1), is_kept + is_queued) /= is_kept) cycle
      state(b + 1) = ior(state(b + 1), is_queued)
      call append(short, b)
    end do
    held = 0
  end subroutine let_all_go

  subroutine remember(b)               ! as many as the long queue has
    integer(int64), intent(in) :: b
    integer(int64) :: oldest
    state(b + 1) = was_here
    call append(gone, b)
    do while (gone%count > max(long%count, 16_int64))
      call take_first(gone, oldest)
      state(oldest + 1) = iand(state(oldest + 1), not(was_here))
    end do
  end subroutine remember
end module kept_blocks
