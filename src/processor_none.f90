! For a processor without instructions for gcm.f90, argon2.f90 and values.f90, and for programs of other compilers
function can_seal() result(r)
  implicit none
  integer :: r
  r = 0
end function can_seal

subroutine counter_blocks(turn, counter, bytes)
  implicit none
  character(len=1), intent(in) :: turn(:), counter(:)
  character(len=1), intent(inout) :: bytes(:)
  if (size(turn) + size(counter) + size(bytes) > 0) bytes(1) = bytes(1)        ! never called, see can_seal
end subroutine counter_blocks

subroutine multiply_blocks(factor, sum, bytes)
  implicit none
  character(len=1), intent(in) :: factor(:), bytes(:)
  character(len=1), intent(inout) :: sum(:)
  if (size(factor) + size(bytes) > 0) sum(1) = sum(1)            ! never called, see can_seal
end subroutine multiply_blocks

subroutine mix_words(z)
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer(int64), intent(inout) :: z(:)
  z(1) = z(1)                                                    ! never called, see can_seal
end subroutine mix_words

subroutine find_border(gear, cut, bytes)
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer(int64), intent(in) :: gear(:)
  integer(int64), intent(inout) :: cut(:)
  character(len=1), intent(in) :: bytes(:)
  if (size(gear) + size(bytes) > 0) cut(1) = cut(1)              ! never called, see can_seal
end subroutine find_border
