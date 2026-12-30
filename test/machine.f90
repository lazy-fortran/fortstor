! What the tests need beyond Fortran. machine.a2 and hashing_*.a2 supply it, host.f90 for programs of gfortran
module machine_ffi
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  public

  interface
    subroutine copy_bytes(from, to)
      character(len=1), intent(in) :: from(:)
      character(len=1), intent(inout) :: to(:)
    end subroutine copy_bytes

    function can_hash() result(r)      ! 1 if hash_blocks exists
      integer :: r
    end function can_hash

    subroutine hash_blocks(h, k, bytes)          ! SHA-256 of whole blocks. k: the constants of the standard
      import :: int64
      integer(int64), intent(inout) :: h(:)
      integer(int64), intent(in) :: k(:)
      character(len=1), intent(in) :: bytes(:)
    end subroutine hash_blocks
  end interface
end module machine_ffi
