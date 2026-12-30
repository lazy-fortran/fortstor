! Procedures of machine.f90 and of the module of FortOS with this name, for programs that gfortran translates
subroutine move_bytes(from, to, count)
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_intptr_t, c_size_t
  implicit none
  integer(int64), intent(in) :: from, to
  integer, intent(in) :: count
  integer(c_intptr_t) :: ignored
  interface
    function memmove(to, from, count) bind(c) result(r)
      import :: c_size_t, c_intptr_t
      integer(c_intptr_t), value :: to, from
      integer(c_size_t), value :: count
      integer(c_intptr_t) :: r
    end function memmove
  end interface
  ignored = memmove(to, from, int(count, c_size_t))
end subroutine move_bytes

subroutine place_of_bytes(bytes, address)
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc, c_intptr_t
  implicit none
  character(len=1), intent(inout), target, contiguous :: bytes(:)
  integer(int64), intent(out) :: address
  address = 0
  if (size(bytes) > 0) address = int(transfer(c_loc(bytes(1)), 0_c_intptr_t), int64)
end subroutine place_of_bytes

subroutine copy_bytes(from, to)
  implicit none
  character(len=1), intent(in) :: from(:)
  character(len=1), intent(inout) :: to(:)
  to(1:size(from)) = from
end subroutine copy_bytes

function can_hash() result(r)
  implicit none
  integer :: r
  r = 0
end function can_hash

subroutine hash_blocks(h, k, bytes)    ! never called, see can_hash
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer(int64), intent(inout) :: h(:)
  integer(int64), intent(in) :: k(:)
  character(len=1), intent(in) :: bytes(:)
  if (size(k) + size(bytes) > 0) h = 0
end subroutine hash_blocks
