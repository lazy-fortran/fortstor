! For programs without a compressor, such as FortOS. They write packs as they are and refuse those that are compressed
module compression
  implicit none
  private
  public :: compress, expand

contains

  subroutine compress(bytes, goal, length)           ! length 0: goal holds nothing, bytes stay as they are
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: goal(:)
    integer, intent(out) :: length
    length = 0
    if (size(bytes) > size(goal)) goal(1) = goal(1)
  end subroutine compress

  subroutine expand(bytes, goal, is_done)            ! goal has the size that was compressed
    character(len=1), intent(in) :: bytes(:)
    character(len=1), intent(inout) :: goal(:)
    logical, intent(out) :: is_done
    is_done = .false.
    if (size(bytes) > size(goal)) goal(1) = goal(1)
  end subroutine expand
end module compression
