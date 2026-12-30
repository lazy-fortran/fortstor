! What byte_numbers.f90 needs of the module of FortOS with this name, for programs that fpm builds
module machine_ffi
  implicit none
  private
  public :: copy_bytes

contains

  subroutine copy_bytes(from, to)
    character(len=1), intent(in), contiguous :: from(:)
    character(len=1), intent(inout), contiguous :: to(:)
    to(1:size(from)) = from
  end subroutine copy_bytes
end module machine_ffi
