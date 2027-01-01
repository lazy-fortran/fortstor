! What a processor may do for gcm.f90, argon2.f90 and values.f90. processor_x86_64.a2 supplies it, processor_none.a2 and .f90 do not.
module processor_ffi
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  public

  interface
    function can_seal() result(r)      ! 1 if the others exist
      integer :: r
    end function can_seal

    subroutine counter_blocks(turn, counter, bytes)              ! whole blocks. The last 4 bytes of the counter go up
      character(len=1), intent(in) :: turn(:), counter(:)
      character(len=1), intent(inout) :: bytes(:)
    end subroutine counter_blocks

    subroutine multiply_blocks(factor, sum, bytes)               ! sum := (sum + block) * factor for each
      character(len=1), intent(in) :: factor(:), bytes(:)
      character(len=1), intent(inout) :: sum(:)
    end subroutine multiply_blocks

    subroutine mix_words(z)            ! of a block of argon2.f90: P for the rows, then for the columns
      import :: int64
      integer(int64), intent(inout) :: z(:)
    end subroutine mix_words

    subroutine find_border(gear, cut, bytes)         ! cut(1) := 2*cut(1) + gear(byte + 1) for each, without regard to overflow, up to
      import :: int64                                ! the first that leaves it below 2**44. cut(2): so many bytes, at least 1
      integer(int64), intent(in) :: gear(:)
      integer(int64), intent(inout) :: cut(:)
      character(len=1), intent(in) :: bytes(:)
    end subroutine find_border
  end interface
end module processor_ffi
