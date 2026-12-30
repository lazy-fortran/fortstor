! What byte_numbers.f90 needs of the module of FortOS with this name, for programs that fpm builds
module machine_ffi
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  implicit none
  private
  public :: copy_bytes

contains

  subroutine copy_bytes(from, to)      ! as texts, which are copied at once. gfortran copies arrays byte by byte
    character(len=1), intent(in), target, contiguous :: from(:)
    character(len=1), intent(inout), target, contiguous :: to(:)
    character(len=size(from)), pointer :: a, b
    call c_f_pointer(c_loc(from), a)
    call c_f_pointer(c_loc(to), b)
    b = a
  end subroutine copy_bytes
end module machine_ffi
