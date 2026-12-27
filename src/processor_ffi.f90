! What a processor may do for gcm.f90 and argon2.f90. processor_x86_64.a2 supplies it, processor_none.a2 and .f90 do not.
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
  end interface
end module processor_ffi
