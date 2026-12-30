! Instead of Zstandard in the tests, which F1 cannot translate: turns the bytes around and adds one, for three of four frames
module compression
  implicit none
  private
  public :: compress, expand

contains

  subroutine compress(bytes, goal, length)
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: goal(:)
    integer, intent(out) :: length
    integer :: i
    length = 0
    if (mod(size(bytes)/8, 4) == 0) return
    length = size(bytes) + 1
    do i = 1, size(bytes)
      goal(length - i) = bytes(i)
    end do
    goal(length) = '!'
  end subroutine compress

  subroutine expand(bytes, goal, is_done)
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: goal(:)
    logical, intent(out) :: is_done
    integer :: i
    is_done = size(bytes) == size(goal) + 1
    if (.not. is_done) return
    is_done = bytes(size(bytes)) == '!'
    do i = 1, size(goal)
      goal(i) = bytes(size(bytes) - i)
    end do
  end subroutine expand
end module compression
